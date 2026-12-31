# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Holtrop-Mennen hull inputs derived from the committed KCS grid (issue 7715).

Comparators:
- closed-form box and V-section prisms for the section, waterplane and
  volume-moment integrators (area, centroid, CWP, CM, LCB);
- Tokyo 2015 KCS particulars (https://t2015.nmri.go.jp/kcs_gc.html) give
  B 32.2 m, T 10.8 m, CB 0.6505 on Lpp 230 m and LCB -1.48% Lpp,
  positive forward from the midpoint between perpendiculars;
- ``docs/domains/cfd/parametric-hull-generator.md`` records that LCB and
  a derived CWP of 0.831 using Lpp and beam;
- the grid readme note 4, "DLWL of KCS is located under the transom lower
  end", so the immersed transom area at rest is zero.
Holtrop uses Lwl for CWP and measures LCB forward from the waterline
midpoint in percent of Lwl. These values, CM, ABT and hB are regression
checks on the grid integration.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.naval_architecture import kcs_holtrop_inputs as ki
from digitalmodel.naval_architecture.hull_ingest import HullTransform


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


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("polygon,x0,x1,area,z", [
    (BOX, -5, 5, 12.0, -1.5),  # 4 x 3, halfway down
    (VEE, 0, 8, 4.5, -1.0),   # 3 x 3 / 2, one third down from the base
])
def test_flat_ends_from_waterplane(polygon, x0, x1, area, z, reverse):
    tris = _prism(polygon, x0, x1)
    if reverse:
        tris = [tuple(reversed(tri)) for tri in tris]
    wp = ki.waterplane(tris)
    for key, outside in [("x_min_m", -np.inf), ("x_max_m", np.inf)]:
        x = wp[key]
        sec = ki.section(tris, x)
        assert sec["x_m"] == x
        assert sec["area_m2"] == pytest.approx(area)
        assert sec["centroid_z_m"] == pytest.approx(z)
        off = ki.section(tris, np.nextafter(x, outside))
        assert off["area_m2"] == 0.0 and off["centroid_z_m"] is None


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("waterline_z", [0, -2])
def test_flat_first_section_under_overhang_on_waterline(reverse, waterline_z):
    # The overhang reaches X = -6, but only the box from X = -5 is immersed.
    profile = [(5, 1), (-6, 1), (-6, 0), (-5, 0), (-5, -3), (5, -3)]
    transform = HullTransform(1, "+y", (0, 0, waterline_z))
    tris = transform.apply(_prism(profile, -2, 2))
    if reverse:
        tris = [tuple(reversed(tri)) for tri in tris]

    x = ki.waterplane(tris, waterline_z)["x_min_m"]
    assert x == -5
    for station in (x, x + 0.01):
        sec = ki.section(tris, station, waterline_z)
        assert sec["area_m2"] == pytest.approx(4 * 3)
        assert sec["centroid_z_m"] == pytest.approx(waterline_z - 3 / 2)
    outside = ki.section(tris, np.nextafter(x, -np.inf), waterline_z)
    assert outside["area_m2"] == 0.0 and outside["centroid_z_m"] is None


def test_section_integer_mesh_and_raised_waterline():
    tris = np.array(_prism(BOX, -5, 5), dtype=np.int32)
    sec = ki.section(tris, np.int64(-5), np.uint8(1))
    # Full rectangle, Z from -3 to +1.
    assert sec == {"x_m": -5.0, "area_m2": 16.0, "centroid_z_m": -1.0}


@pytest.mark.parametrize("name", ["x", "waterline_z", "tris"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
    datetime.timedelta(days=1), np.timedelta64(1, "D"),
    datetime.datetime(2025, 1, 1), np.datetime64("2025-01-01"),
    1 + 0j, np.complex128(1j), "bad", "1",
])
def test_section_refuses_invalid_inputs(name, bad):
    tris = _prism(BOX, -5, 5)
    args = {"tris": tris, "x": 0, "waterline_z": 0}
    if name == "tris":
        # A mixed sequence must be checked before NumPy can promote booleans.
        tris[0] = ((-5, bad, -3), *tris[0][1:])
    else:
        args[name] = bad
    with pytest.raises((TypeError, ValueError), match=rf"^{name} must"):
        ki.section(**args)


@pytest.mark.parametrize("missing", [np.nan, np.ma.masked])
def test_section_refuses_missing_coordinate_column(missing):
    tris = np.ma.array(_prism(BOX, -5, 5))
    tris[:, :, 1] = missing
    with pytest.raises(ValueError, match="tris"):
        ki.section(tris, 0)


def test_section_refuses_missing_coordinate_axis():
    tris = np.array(_prism(BOX, -5, 5))
    with pytest.raises(ValueError, match="tris"):
        ki.section(tris[:, :, :2], 0)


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


def test_kcs_lpp_and_waterline_references(kcs):
    h, d = kcs["hull_inputs"], kcs["derived"]
    # X increases aft from midships. Tokyo 2015 gives -1.48% Lpp forward.
    x = d["lcb_x_m"]
    assert -100 * x / 230 == pytest.approx(-1.48, abs=0.005)
    # The generator's CWP on Lpp is a regression value, rounded to 3 places.
    area = d["waterplane_area_m2"]
    assert area / (230 * 32.2) == pytest.approx(0.831, abs=0.0005)

    # Holtrop uses the midpoint and length of the waterline instead.
    midpoint = d["waterline_midpoint_x_m"]
    assert midpoint == pytest.approx((-115.000609 + 117.465187) / 2, abs=1e-6)
    lwl = h["length_waterline_m"]
    assert h["lcb_percent_lwl_forward"] == pytest.approx(100 * (midpoint - x) / lwl)
    assert h["waterplane_coefficient"] == pytest.approx(area / (lwl * 32.2))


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
    assert "H82 p. 166" in kcs["not_established"]["stern_shape_cstern"]


def test_kcs_inputs_feed_the_tool(kcs):
    from digitalmodel.naval_architecture.holtrop_mennen import hull_resistance_holtrop

    out = hull_resistance_holtrop(
        **kcs["hull_inputs"], stern_shape_cstern=0,
        appendage_areas_m2=[], appendage_form_factors=[], speeds_knots=[24.0],
    )
    assert out["rows"][0]["status"] == "computed"
