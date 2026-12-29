# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Holtrop-Mennen hull inputs derived from the committed KCS grid (issue 7715).

Comparators:
- closed-form box and V-section prisms for the section, waterplane and
  volume-moment integrators (area, centroid, CWP, CM, LCB);
- stated KCS particulars: B 32.2 m, T 10.8 m, CB 0.6505 on Lpp 230 m
  (offsets-table header, as held in ``kcs_geometry.KCS_FULL_SCALE``);
- the grid readme note 4, "DLWL of KCS is located under the transom lower
  end", so the immersed transom area at rest is zero.
CWP, CM, LCB, ABT and hB have no stated KCS value in the repository: they are
pinned as derived values of this tessellation, not as validation.
"""

import pytest

from digitalmodel.naval_architecture import kcs_holtrop_inputs as ki


def _quad(a, b, c, d):
    return [(a, b, c), (a, c, d)]


def _prism(section, x0, x1):
    """Closed prism along X from a closed (y, z) polygon, outward normals."""
    tris = []
    n = len(section)
    for i in range(n):
        (y1, z1), (y2, z2) = section[i], section[(i + 1) % n]
        tris += _quad((x0, y1, z1), (x0, y2, z2), (x1, y2, z2), (x1, y1, z1))
    for k in range(1, n - 1):
        p = [section[0], section[k], section[k + 1]]
        tris.append(tuple((x1, y, z) for y, z in p))
        tris.append(tuple((x0, y, z) for y, z in reversed(p)))
    return tris


BOX = [(-2.0, -3.0), (2.0, -3.0), (2.0, 1.0), (-2.0, 1.0)]  # B 4, T 3, freeboard 1
VEE = [(0.0, -3.0), (2.0, 1.0), (-2.0, 1.0)]  # keel at -3, half-width 1.5 at Z = 0


def test_box_prism_closed_forms():
    tris = _prism(BOX, -5.0, 5.0)
    wp = ki.waterplane(tris)
    assert wp["area_m2"] == pytest.approx(40.0, rel=1e-12)
    assert wp["length_m"] == pytest.approx(10.0, rel=1e-12)
    assert wp["beam_m"] == pytest.approx(4.0, rel=1e-12)
    sec = ki.section(tris, x=1.3)
    assert sec["area_m2"] == pytest.approx(12.0, rel=1e-12)
    assert sec["centroid_z_m"] == pytest.approx(-1.5, rel=1e-12)
    vol = ki.volume_and_lcb(tris)
    assert vol["volume_m3"] == pytest.approx(120.0, rel=1e-12)
    assert vol["centroid_x_m"] == pytest.approx(0.0, abs=1e-12)


def test_vee_prism_centroid_at_two_thirds_depth():
    tris = _prism(VEE, 0.0, 8.0)
    sec = ki.section(tris, x=4.0)
    # Triangle below Z = 0: width 3, depth 3, area 4.5, centroid at -1.
    assert sec["area_m2"] == pytest.approx(4.5, rel=1e-12)
    assert sec["centroid_z_m"] == pytest.approx(-1.0, rel=1e-12)
    assert ki.waterplane(tris)["area_m2"] == pytest.approx(24.0, rel=1e-12)
    assert ki.volume_and_lcb(tris)["centroid_x_m"] == pytest.approx(4.0, rel=1e-12)


def test_inverted_winding_gives_the_same_magnitudes():
    tris = [tuple(reversed(t)) for t in _prism(BOX, -5.0, 5.0)]
    assert ki.waterplane(tris)["area_m2"] == pytest.approx(40.0, rel=1e-12)
    assert ki.section(tris, x=0.2)["centroid_z_m"] == pytest.approx(-1.5, rel=1e-12)
    assert ki.volume_and_lcb(tris)["volume_m3"] == pytest.approx(120.0, rel=1e-12)


def test_section_outside_body_is_empty():
    sec = ki.section(_prism(BOX, -5.0, 5.0), x=6.0)
    assert sec["area_m2"] == 0.0 and sec["centroid_z_m"] is None


@pytest.fixture(scope="module")
def kcs():
    return ki.kcs_holtrop_inputs()


def test_kcs_stated_particulars(kcs):
    h = kcs["hull_inputs"]
    assert h["beam_m"] == pytest.approx(32.2, abs=1e-3)
    assert h["draft_m"] == pytest.approx(10.8, abs=1e-3)
    assert h["draft_forward_m"] == h["draft_m"]
    cb_lpp = h["displacement_volume_m3"] / (230.0 * 32.2 * 10.8)
    assert cb_lpp == pytest.approx(0.6505, abs=5e-4)


def test_kcs_transom_dry_at_rest(kcs):
    assert kcs["hull_inputs"]["transom_area_m2"] == 0.0


def test_kcs_derived_values_pinned(kcs):
    h, d = kcs["hull_inputs"], kcs["derived"]
    pinned = {
        "length_waterline_m": 232.466,
        "waterplane_coefficient": 0.82205,
        "midship_coefficient": 0.98384,
        "lcb_percent_lwl_forward": -0.93423,
        "bulb_transverse_area_m2": 29.303,
        "bulb_centre_height_m": 5.2298,
    }
    for key, value in pinned.items():
        assert h[key] == pytest.approx(value, abs=5e-4 * max(1.0, abs(value))), key
    assert d["stem_waterline_x_m"] == pytest.approx(-0.5 * 230.0, abs=1e-2)  # stem at FP
    assert d["bulb_area_at_fp_m2"] == pytest.approx(h["bulb_transverse_area_m2"], rel=1e-3)
    assert 0.0 < h["bulb_centre_height_m"] <= 0.6 * h["draft_forward_m"]  # H84 sec. 2


def test_kcs_cstern_not_established(kcs):
    assert "stern_shape_cstern" not in kcs["hull_inputs"]
    assert kcs["not_established"]["stern_shape_cstern"]


def test_kcs_inputs_feed_the_tool(kcs):
    from digitalmodel.naval_architecture.holtrop_mennen import hull_resistance_holtrop

    out = hull_resistance_holtrop(
        **kcs["hull_inputs"], stern_shape_cstern=0,
        appendage_areas_m2=[], appendage_form_factors=[], speeds_knots=[24.0],
    )
    assert out["rows"][0]["status"] == "computed"


@pytest.mark.parametrize("shape,x0,x1,area,zc", [
    (BOX, -5.0, 5.0, 12.0, -1.5),
    (VEE, 0.0, 8.0, 4.5, -1.0),
])
def test_flat_end_sections(shape, x0, x1, area, zc):
    tris = _prism(shape, x0, x1)
    wp = ki.waterplane(tris)
    for x in (wp["x_min_m"], wp["x_max_m"]):
        section = ki.section(tris, x)
        assert section["area_m2"] == pytest.approx(area)
        assert section["centroid_z_m"] == pytest.approx(zc)
