"""Tests for the generic prismatic hull library and roll damping sweeps."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import roll_damping_components as rdc
from digitalmodel.hydrodynamics import roll_damping_hull_library as lib

BOX = lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0)


def test_box_hydrostatics_match_closed_form():
    assert BOX.sigma == 1.0
    assert BOX.girth == pytest.approx(40.0)
    assert BOX.kb() == pytest.approx(2.5, rel=1e-6)
    assert BOX.gm() == pytest.approx(10.5, rel=1e-6)


@pytest.mark.parametrize("shape", ["rounded", "chamfer"])
def test_corner_forms_area_girth_and_contour(shape):
    hull = lib.HullForm(shape, shape, 100.0, 30.0, 5.0, 7.0, corner=1.5)
    pts = lib.section_contour(hull, 300)
    poly = np.vstack([pts, pts[:1]])
    area = 0.5 * abs((poly[:-1, 0] * poly[1:, 1] - poly[1:, 0] * poly[:-1, 1]).sum())
    girth = np.hypot(*np.diff(pts, axis=0).T).sum()
    assert area == pytest.approx(hull.section_area, rel=2e-4)
    assert girth == pytest.approx(hull.girth, rel=2e-4)
    assert hull.sigma < 1.0
    assert hull.bilge_radius > 0.0


def test_eq35_route_matches_components_module():
    r = lib.evaluate(BOX, math.radians(5.0), panels=80)
    expected = rdc.barge_eddy_damping(1025.0, 100.0, 30.0, 5.0, -2.0, math.radians(5.0), r.omega)
    assert r.eddy == pytest.approx(expected)
    assert r.eddy_method == "eq35_sharp_barge"
    assert lib.FLAG_STRIP_THEORY in r.flags


def test_natural_period_uses_strip_theory_added_inertia():
    r = lib.evaluate(BOX, math.radians(5.0), panels=80)
    assert r.natural_period == pytest.approx(2 * math.pi * math.sqrt((r.i44 + r.a44) / r.c44), rel=1e-5)
    # Strip-theory added inertia about G is well above the 0.25 I44 often assumed.
    assert 0.5 < r.a44 / r.i44 < 0.9
    assert r.b_crit == pytest.approx(2 * math.sqrt(r.c44 * (r.i44 + r.a44)))


def test_eddy_is_linear_in_amplitude_and_friction_is_not():
    r3 = lib.evaluate(BOX, math.radians(3.0), panels=80)
    r6 = lib.evaluate(BOX, math.radians(6.0), panels=80)
    assert r6.eddy / r3.eddy == pytest.approx(2.0)
    assert 1.0 < r6.friction / r3.friction < 2.0
    assert r6.wave == pytest.approx(r3.wave)


def test_rounded_bilge_reduces_eddy_and_keels_add_damping():
    rounded = lib.HullForm("r", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5)
    keeled = lib.HullForm("rk", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5, keel_breadth=0.45, keel_length_fraction=0.5)
    box = lib.evaluate(BOX, math.radians(5.0), panels=80)
    r = lib.evaluate(rounded, math.radians(5.0), panels=80)
    rk = lib.evaluate(keeled, math.radians(5.0), panels=80)
    assert r.eddy < 0.2 * box.eddy
    assert r.eddy_alternative == pytest.approx(rdc.barge_eddy_damping(1025.0, 100.0, 30.0, 5.0, -2.0, math.radians(5.0), r.omega))
    assert rk.bilge_keel > 0.0 and r.bilge_keel == 0.0
    assert rk.eddy == pytest.approx(r.eddy)


def test_flags_for_chamfer_and_keel_on_sharp_corner():
    chamfer = lib.HullForm("c", "chamfer", 100.0, 30.0, 5.0, 7.0, corner=1.5)
    box_keel = lib.HullForm("bk", "box", 100.0, 30.0, 5.0, 7.0, keel_breadth=0.45, keel_length_fraction=0.5)
    assert lib.FLAG_CHAMFER_AS_LEWIS in lib.evaluate(chamfer, 0.1, panels=60).flags
    assert lib.FLAG_KEEL_ON_SHARP_BILGE in lib.evaluate(box_keel, 0.1, panels=60).flags
    assert rdc.FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES in lib.evaluate(BOX, math.radians(12), panels=60).flags


def test_forced_period_keeps_critical_basis():
    free = lib.evaluate(BOX, math.radians(5.0), panels=60)
    forced = lib.evaluate(BOX, math.radians(5.0), omega=0.6, panels=60)
    assert forced.omega == 0.6
    assert forced.b_crit == pytest.approx(free.b_crit)
    assert forced.eddy == pytest.approx(free.eddy * 0.6 / free.omega)


def test_roll_velocity_split_on_a_box():
    pts = lib.section_contour(BOX, 120)
    v = lib.roll_velocity_on_contour(pts, (0.0, 2.0), 1.0, 0.1)
    bottom = np.isclose(v["y"], -5.0)
    # On the flat bottom the along-plating part is constant (lever 7 m) and the
    # normal part grows linearly with x; total speed peaks at the corners.
    np.testing.assert_allclose(np.abs(v["tangential"][bottom]), 0.7, rtol=1e-9)
    np.testing.assert_allclose(np.abs(v["normal"][bottom]), 0.1 * np.abs(v["x"][bottom]), rtol=1e-9)
    assert np.argmax(v["speed"]) in np.flatnonzero(np.hypot(np.abs(v["x"]) - 15, v["y"] + 5) < 1.0)


def test_hull_family_and_sweep_rows():
    base = lib.HullForm("rounded", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5)
    hulls = lib.hull_family(base, beam_draft=[4, 6], corner_beam=[0.0, 0.05], kg_draft=[1.0])
    assert len(hulls) == 4
    assert {h.shape for h in hulls} == {"box", "rounded"}
    rows = lib.sweep(hulls[:2], [5.0], panels=60)
    assert all(row["error"] == "" for row in rows)
    assert rows[0]["pct_total"] > rows[0]["pct_viscous"] > 0.0


def test_sweep_records_domain_errors_without_stopping():
    deep_g = lib.HullForm("lowgm", "box", 100.0, 10.0, 8.0, 9.5)
    rows = lib.sweep([deep_g], [5.0], panels=40)
    assert rows[0]["error"]


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(shape="box", corner=1.0),
        dict(shape="rounded", corner=0.0),
        dict(shape="rounded", corner=6.0),
        dict(shape="box", keel_breadth=0.3),
        dict(shape="oval"),
    ],
)
def test_invalid_hulls_raise(kwargs):
    base = dict(name="x", shape="box", length=100.0, beam=30.0, draft=5.0, kg=7.0)
    base.update(kwargs)
    with pytest.raises(rdc.RollDampingComponentError):
        lib.HullForm(**base)


def test_explorer_constants_rebuild_evaluate():
    """The chart constants plus the closed forms reproduce evaluate()."""
    import math

    from digitalmodel.hydrodynamics import roll_damping_components as rdc
    from digitalmodel.hydrodynamics import roll_damping_hull_library as lib

    for hull in (
        lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0),
        lib.HullForm("rk", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5, keel_breadth=0.45, keel_length_fraction=0.5),
    ):
        k = lib.explorer_constants(hull, panels=60)
        amp = math.radians(10.0)
        ref = lib.evaluate(hull, amp, panels=60)
        w = k["omega"]
        assert w == pytest.approx(ref.omega, rel=1e-9)
        if hull.shape == "box":
            eddy = rdc.barge_eddy_damping(k["rho"], k["length"], k["beam"], k["draft"], k["og"], amp, w)
        else:
            eddy = k["length"] * 4.0 / (3.0 * math.pi) * k["rho"] * k["draft"] ** 4 * amp * w * k["cr"]
        assert eddy == pytest.approx(ref.eddy, rel=1e-9)
        fric = rdc.friction_damping_turbulent(k["rho"], k["nu"], k["wetted_area"], k["friction_radius"], amp, w)
        assert fric == pytest.approx(ref.friction, rel=1e-9)
        assert k["wave"] == pytest.approx(ref.wave, rel=1e-9)
        assert k["b_crit"] == pytest.approx(ref.b_crit, rel=1e-9)


def test_explorer_constants_reject_chamfer():
    from digitalmodel.hydrodynamics import roll_damping_hull_library as lib

    with pytest.raises(lib.rdc.RollDampingComponentError):
        lib.explorer_constants(lib.HullForm("c", "chamfer", 100.0, 30.0, 5.0, 7.0, corner=1.5))


@pytest.mark.parametrize("shape", ["rounded", "chamfer"])
def test_largest_corner_has_no_zero_length_panel(shape):
    hull = lib.HullForm("full", shape, 100.0, 30.0, 5.0, 7.0, corner=5.0)
    pts = lib.section_contour(hull, 60)
    assert np.min(np.hypot(*np.diff(pts, axis=0).T)) > 0.0


def test_forced_roll_reports_added_inertia_at_the_forced_frequency():
    hull = lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0)
    natural = lib.evaluate(hull, 0.1)
    forced = lib.evaluate(hull, 0.1, omega=1.5 * natural.omega)
    assert forced.a44 != pytest.approx(natural.a44, rel=1e-3)
    assert forced.b_crit == pytest.approx(natural.b_crit)


def test_sweep_reports_a_zero_period_and_continues():
    hull = lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0)
    bad, good = lib.sweep([hull], [5.0], [0.0, 9.0])
    assert "period" in bad["error"] and good["error"] == ""


def test_rounded_eddy_alternative_is_not_an_upper_bound():
    hull = lib.HullForm("rounded", "rounded", 100, 10, 5, 2.5, corner=.25)
    result = lib.evaluate(hull, .1, .6)
    assert result.eddy / result.eddy_alternative == pytest.approx((2/3)*3.210665/(1.5*1.25))
    assert "(upper bound)" not in lib.__doc__


@pytest.mark.parametrize("name", ["rho", "gravity"])
def test_boolean_fluid_properties(name):
    with pytest.raises(ValueError, match=name):
        lib.evaluate(BOX, .1, **{name: True})


def test_boolean_kg():
    with pytest.raises(ValueError, match="kg"):
        lib.HullForm("box", "box", 100, 30, 5, True)


@pytest.mark.parametrize("amplitude", [True, None])
def test_bad_amplitude_preserves_next_row(amplitude):
    bad, good = lib.sweep([BOX], [amplitude, 5], [10])
    assert bad["error"]
    assert good["pct_total"] == pytest.approx(8.16883, abs=.00001)


@pytest.mark.parametrize("periods", [[], [None]])
def test_only_omitted_periods_select_natural_frequency(periods):
    rows = lib.sweep([BOX], [5], periods)
    assert len(rows) == len(periods)
    assert all(row["error"] for row in rows)
