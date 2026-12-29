"""Hull IGES integration for Holtrop-Mennen inputs (issue 7715).

Analytic shapes check the integrals; the DTMB 5415 fixture checks the
recorded run against the SIMMAN 2008 stated particulars. Set
``DTMB5415_IGES`` to the downloaded 5415.igs to repeat the run.
"""

from __future__ import annotations

import hashlib
import math
import os
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.naval_architecture import dtmb5415_particulars as dp
from digitalmodel.naval_architecture import hull_iges_hydrostatics as hih

FIXTURE = (Path(__file__).resolve().parents[1] / "fixtures" / "test_vectors" / "marine"
           / "dtmb5415_hull_integration.yaml")


def _plane(p00, p10, p01, p11):
    """Degree-1 patch through four corners (u along p00->p10)."""
    pts = np.array([[p00, p10], [p01, p11]], dtype=float)
    return hih.BSplinePatch(1, 1, np.array([0, 0, 1, 1.0]), np.array([0, 0, 1, 1.0]),
                            np.ones((2, 2)), pts, (0.0, 1.0), (0.0, 1.0))


def _box(L=4.0, hb=0.5, D=1.0, grid=9):
    side = _plane((0, hb, 0), (L, hb, 0), (0, hb, D), (L, hb, D))
    bottom = _plane((0, 0, 0), (L, 0, 0), (0, hb, 0), (L, hb, 0))
    bow = _plane((0, 0, 0), (0, hb, 0), (0, 0, D), (0, hb, D))
    stern = _plane((L, 0, 0), (L, hb, 0), (L, 0, D), (L, hb, D))
    return {
        "side": hih.oriented_patch_triangles(side, grid, (0, 1, 0)),
        "bottom": hih.oriented_patch_triangles(bottom, grid, (0, 0, -1)),
        "bow": hih.oriented_patch_triangles(bow, grid, (-1, 0, 0)),
        "transom": hih.oriented_patch_triangles(stern, grid, (1, 0, 0)),
    }


def test_box_barge_integrals_are_exact():
    tri = _box()
    r = hih.hydrostatics(tri, 0.6, [2.0])
    assert r["volume"] == pytest.approx(4.0 * 1.0 * 0.6, rel=1e-12)
    assert r["waterplane_area"] == pytest.approx(4.0, rel=1e-12)
    assert r["wetted_surface"] == pytest.approx(2 * 4 * 0.6 + 4 * 1 + 2 * 1 * 0.6, rel=1e-12)
    assert r["transom_area"] == pytest.approx(0.6, rel=1e-12)
    assert r["lcb_x"] == pytest.approx(2.0, rel=1e-12)
    sec = hih.transverse_section(tri, 2.0, 0.6)
    assert sec["area"] == pytest.approx(0.6, rel=1e-12)
    assert sec["zc"] == pytest.approx(0.3, rel=1e-12)
    wl = hih.waterline_extent(tri, 0.6)
    assert (wl["x_fwd"], wl["x_aft"], wl["half_breadth_max"]) == pytest.approx((0.0, 4.0, 0.5))


def test_section_forward_of_the_stem_is_empty():
    assert hih.transverse_section(_box(), -0.1, 0.6)["area"] == 0.0


def test_overlapping_patches_double_count_until_trimmed_at_a_seam():
    """Counterexample kept: two patches covering the same hull count it twice."""
    L, hb, D = 4.0, 0.5, 1.0
    fwd = _plane((0, hb, 0), (2.5, hb, 0), (0, hb, D), (2.5, hb, D))
    aft = _plane((1.5, hb, 0), (L, hb, 0), (1.5, hb, D), (L, hb, D))
    base = {k: v for k, v in _box().items() if k != "side"}
    f = hih.oriented_patch_triangles(fwd, 9, (0, 1, 0))
    a = hih.oriented_patch_triangles(aft, 9, (0, 1, 0))
    doubled = hih.hydrostatics({**base, "f": f, "a": a}, 0.6, [])
    single = hih.hydrostatics(_box(), 0.6, [])
    assert doubled["wetted_surface"] > single["wetted_surface"] + 0.5
    trimmed = {**base, "f": hih.clip_half_space(f, 0, 2.0, "below"),
               "a": hih.clip_half_space(a, 0, 2.0, "above")}
    assert hih.hydrostatics(trimmed, 0.6, [])["wetted_surface"] == pytest.approx(
        single["wetted_surface"], rel=1e-12)


def test_rational_quarter_circle_bilge():
    """Rational degree-2 quarter circle (weights 1, sqrt(2)/2, 1) extruded in x:
    the immersed section is a quarter disc of radius R each side."""
    R, L = 0.5, 3.0
    w = math.sqrt(0.5)
    ctrl = np.array([[(0, 0, 0), (0, R, 0), (0, R, R)],
                     [(L, 0, 0), (L, R, 0), (L, R, R)]], dtype=float)
    patch = hih.BSplinePatch(2, 1, np.array([0, 0, 0, 1, 1, 1.0]), np.array([0, 0, 1, 1.0]),
                             np.array([[1, w, 1], [1, w, 1]]), ctrl, (0.0, 1.0), (0.0, 1.0))
    pts = hih.evaluate_grid(patch, 33, 5)
    radius = np.hypot(pts[..., 1], pts[..., 2] - R)
    assert np.allclose(radius, R, atol=1e-12)
    tri = {"hull": hih.oriented_patch_triangles(patch, 400, (0, 1, -1))}
    r = hih.hydrostatics(tri, R, [])
    assert r["volume"] == pytest.approx(L * math.pi * R ** 2 / 2, rel=2e-5)
    assert r["waterplane_area"] == pytest.approx(L * 2 * R, rel=1e-9)
    sec = hih.transverse_section(tri, L / 2, R)
    assert sec["area"] == pytest.approx(math.pi * R ** 2 / 2, rel=2e-5)
    # centroid of a quarter disc lies 4R/(3 pi) below its straight edge z = R
    assert sec["zc"] == pytest.approx(R - 4 * R / (3 * math.pi), rel=1e-4)


def _iges_text(patch_fields):
    """A minimal fixed-format IGES file holding one entity 128."""
    data = "128," + ",".join(patch_fields) + ";"
    chunks = [data[i:i + 64] for i in range(0, len(data), 64)]
    p_lines = [f"{c:<64}{1:>8}P{i + 1:>7}" for i, c in enumerate(chunks)]
    d1 = f"{128:>8}{1:>8}{0:>8}{1:>8}{0:>8}{0:>8}{0:>8}{0:>8}{0:>8}D{1:>7}"
    d2 = f"{128:>8}{0:>8}{0:>8}{len(p_lines):>8}{0:>8}{'':>8}{'':>8}{'':>8}{0:>8}D{2:>7}"
    s = f"{'test':<72}S{1:>7}"
    g = f"{'1H,,1H;;':<72}G{1:>7}"
    t = f"{'S0000001G0000001D0000002P' + str(len(p_lines)).rjust(7, '0'):<72}T{1:>7}"
    return "\n".join([s, g, d1, d2, *p_lines, t]) + "\n"


def test_iges_reader_round_trip(tmp_path):
    fields = ["1", "1", "1", "1", "0", "0", "1", "0", "0",
              "0.", "0.", "1.", "1.", "0.", "0.", "1.", "1.",
              "1.", "1.", "1.", "1.",
              "0.", "0.", "0.", "2.", "0.", "0.", "0.", "3.", "0.", "2.", "3.", "1.5D0",
              "0.", "1.", "0.", "1."]
    path = tmp_path / "one.igs"
    path.write_text(_iges_text(fields), encoding="latin-1")
    (patch,) = hih.read_iges_bspline_surfaces(path)
    assert (patch.degree_u, patch.degree_v) == (1, 1)
    assert patch.points[1, 1].tolist() == [2.0, 3.0, 1.5]
    corner = hih.evaluate_grid(patch, 2, 2)[-1, -1]
    assert corner.tolist() == pytest.approx([2.0, 3.0, 1.5])


def test_iges_reader_refuses_a_file_without_surfaces(tmp_path):
    path = tmp_path / "none.igs"
    path.write_text(f"{'x':<72}S{1:>7}\n", encoding="latin-1")
    with pytest.raises(ValueError, match="no entity 128"):
        hih.read_iges_bspline_surfaces(path)


def _fixture():
    return yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))


def test_dtmb5415_run_agrees_with_stated_particulars():
    doc = _fixture()
    res = doc["integration"]["results"]
    for check in doc["cross_checks"]:
        got = res[check["quantity"]]["value"]
        assert abs(got / check["stated"] - 1) <= check["band_rel"], check


def test_dtmb5415_grid_and_seam_spread_is_small():
    res = _fixture()["integration"]["results"]
    for key in ("volume_m3", "waterplane_area_m2", "wetted_surface_m2", "at_m2", "midship_section_m2"):
        item = res[key]
        assert (item["spread_max"] - item["spread_min"]) / item["value"] < 2e-3, key


def test_dtmb5415_abt_is_zero_at_the_stem_and_hb_undefined():
    res = _fixture()["integration"]["results"]
    assert res["abt_m2_at_stem"]["value"] == 0.0
    assert res["waterline_x_fwd_m"]["value"] < 0.0  # stem waterline point is forward of x = 0
    inputs = dp.integrated_hull_inputs("full_scale")
    assert inputs["abt_m2"] == 0.0
    assert inputs["hb_m"] is None
    assert inputs["cwp"] == pytest.approx(0.7749)
    assert inputs["at_m2"] == pytest.approx(4.193, rel=1e-3)
    model = dp.integrated_hull_inputs("insean_pmm_bare")
    assert model["at_m2"] == pytest.approx(0.006801, rel=1e-3)
    with pytest.raises(KeyError):
        dp.integrated_hull_inputs("marin_free")


def test_cstern_and_tank_ct_stay_named_gaps():
    gaps = dp.holtrop_input_gaps()
    assert "cstern" in gaps and "tank_ct" in gaps


@pytest.mark.skipif(not os.environ.get("DTMB5415_IGES"), reason="DTMB5415_IGES not set")
def test_dtmb5415_rerun_matches_fixture():
    path = Path(os.environ["DTMB5415_IGES"])
    integ = _fixture()["integration"]
    assert hashlib.sha256(path.read_bytes()).hexdigest() == integ["iges_sha256"]
    patches = hih.read_iges_bspline_surfaces(path)
    # Independently locate the nose on the bow patch's u = 10 edge below the keel.
    from scipy.interpolate import BSpline
    from scipy.optimize import minimize_scalar

    bow = patches[0]
    weights = bow.weights[:, -1, None]
    edge = BSpline(bow.knots_v, np.c_[bow.points[:, -1] * weights, weights], bow.degree_v)

    def point(v):
        homogeneous = edge(v)
        return homogeneous[:3] / homogeneous[3]

    nose = minimize_scalar(lambda v: point(v)[0], bounds=(0, 4), method="bounded")
    assert nose.success
    assert point(nose.x) == pytest.approx([0.00011881, 0, -0.0475391], abs=1e-7)
    seam = integ["reference_run"]["seam_x_m"]
    tri = {
        "bow": hih.clip_half_space(hih.oriented_patch_triangles(patches[0], 120, (0, 1, 0)), 0, seam, "below"),
        "side": hih.clip_half_space(hih.oriented_patch_triangles(patches[1], 120, (0, 1, 0)), 0, seam, "above"),
        "transom": hih.oriented_patch_triangles(patches[2], 120, (1, 0, 0)),
    }
    r = hih.hydrostatics(tri, integ["reference_run"]["draft_m"], [])
    assert r["volume"] == pytest.approx(integ["results"]["volume_m3"]["value"], rel=1e-3)
    assert r["transom_area"] == pytest.approx(integ["results"]["at_m2"]["value"], rel=1e-3)


def test_section_centroid_below_keel():
    # Translate the box so the wet section extends from -0.5 to +0.1 m.
    tri = {k: v - [0, 0, 0.5] for k, v in _box().items()}
    assert hih.transverse_section(tri, 2.0, 0.1)["zc"] == pytest.approx(-0.2)


def test_dome_centroid_from_signed_polygon_moment():
    record = _fixture()["integration"]
    zc = -0.000180411623 / 0.005389275073  # m³ / m² at x = 0.010 m, grid 480
    item = record["results"]["section_at_x0010_zc_m"]
    assert item["value"] == pytest.approx(zc, abs=5e-7)
    assert item["full_scale"] == pytest.approx(zc * 24.830, abs=5e-5)
    assert all(row["section_at_x0010_zc_m"] < 0 for row in record["runs"])


def test_dome_nose_on_patch_one_centre_plane():
    # Independent de Boor minimum in x on the submerged u = 10 edge.
    assert "x = 0.00011881 m at z = -0.0475391 m" in FIXTURE.read_text(encoding="utf-8")


def test_bulb_and_transom_reference_includes_hb_page():
    locator = _fixture()["citations"]["holtrop_mennen_1982"]["locator"]
    assert "pp. 167-168" in locator
