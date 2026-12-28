"""Parametric CAD generators: closed-form volumes, cited table rows, and regenerated solids.

Hand values (mm), worked independently of the module code:

- plate flange, OD 200, bore 100, t 20, 8 holes of 18 on a 160 circle:
  pi/4 * 20 * (200^2 - 100^2 - 8 * 18^2) = 5 * pi * (40000 - 10000 - 2592) = 137040 * pi = 430523.857
- hex nut, across flats 40, t 20, bore 24:
  (sqrt(3)/2 * 1600 - pi * 144) * 20 = (1385.6406 - 452.3893) * 20 = 18665.025
- washer, 21 / 40 / 3: pi/4 * (1600 - 441) * 3 = 869.25 * pi = 2730.829
- stepped hub, (100 x 20) + (60 x 50), bore 30:
  pi/4 * ((10000 - 900) * 20 + (3600 - 900) * 50) = pi/4 * 317000 = 248971.218
- padeye, width 200, hole height 150, t 30, hole 60, no cheeks:
  (200 * 150 + pi * 100^2 / 2 - pi * 900) * 30 = (30000 + 15707.963 - 2827.433) * 30 = 1286415.927
- pipe run, OD 10, bore 8, corners (100, 0, 0) with bend radius 20 and (100, 80, 0) as a mitre, end
  (100, 80, 60): centreline 80 + 10 * pi + 60 + 60 = 200 + 10 * pi, area pi/4 * (100 - 64) = 9 * pi
- pin, weld neck flange and clamp segment: worked in the comments beside their entries.
"""

import math

import pytest

from digitalmodel.cad.generators import expected_volume, families, heavy_hex_nut_dims, weld_neck_dims
from digitalmodel.cad.generators.standards import heavy_hex_nut_sizes, weld_neck_sizes

HAND = {
    "plate_flange": (dict(od=200, bore=100, thickness=20, bolt_circle=160, n_bolts=8, bolt_hole_d=18),
                     137040 * math.pi),
    "hex_nut": (dict(across_flats=40, thickness=20, thread_d=24),
                (math.sqrt(3) / 2 * 1600 - math.pi * 144) * 20),
    "washer": (dict(inner_d=21, outer_d=40, thickness=3), 869.25 * math.pi),
    "stepped_hub": (dict(sections=[(100, 20), (60, 50)], bore=30), math.pi / 4 * 317000),
    "padeye": (dict(base_width=200, hole_height=150, thickness=30, hole_d=60),
               (30000 + math.pi * 5000 - math.pi * 900) * 30),
    "stud_bolt": (dict(d=20, length=120), math.pi * 100 * 120),
    "hex_bolt": (dict(d=20, length=80, head_across_flats=30, head_height=13),
                 math.sqrt(3) / 2 * 900 * 13 + math.pi * 100 * 80),
}

# Pin with 2 mm 45-degree chamfers: each chamfer removes the ring between a cylinder r = 15,
# h = 2 and a frustum 15 -> 13: pi*225*2 - pi*2/3*(225 + 195 + 169).
_CH = math.pi * 225 * 2 - math.pi * 2 / 3 * (225 + 195 + 169)
HAND["pin"] = (dict(d=30, length=100, chamfer=2), math.pi * 225 * 100 - 2 * _CH)

# Weld neck flange, flat face: disk pi/4*228.6^2*22.4, cone h = 52.3 from r 67.45 to 57.15,
# bore 102.3 through 74.7, 8 holes of 19.05 through 22.4.
_R1, _R2 = 67.45, 57.15
HAND["weld_neck_flange"] = (
    dict(od=228.6, thickness=22.4, hub_base_d=134.9, hub_weld_d=114.3, length_thru_hub=74.7,
         bolt_circle=190.5, n_bolts=8, bolt_hole_d=19.05, bore=102.3),
    math.pi / 4 * 228.6 ** 2 * 22.4 + math.pi * 52.3 / 3 * (_R1 ** 2 + _R1 * _R2 + _R2 ** 2)
    - math.pi / 4 * 102.3 ** 2 * 74.7 - 8 * math.pi / 4 * 19.05 ** 2 * 22.4,
)

# Clamp segment: half annulus 150..180, two lug blocks x in [150, 240], y in [0, 25], minus the
# part of each block already inside the shell: integral_0^25 (sqrt(180^2 - y^2) - 150) dy.
_S = 0.5 * (25 * math.sqrt(180 ** 2 - 625) + 180 ** 2 * math.asin(25 / 180)) - 150 * 25
HAND["clamp_segment"] = (
    dict(inner_d=300, outer_d=360, length=150, lug_width=60, lug_thickness=25),
    (math.pi / 2 * (180 ** 2 - 150 ** 2) + 2 * (90 * 25 - _S)) * 150,
)

HAND["pipe_run"] = (
    dict(od=10, bore=8, points=[(0, 0, 0), (100, 0, 0), (100, 80, 0), (100, 80, 60)], bend_radii=[20, 0]),
    9 * math.pi * (200 + 10 * math.pi),
)


@pytest.mark.parametrize("family", sorted(HAND))
def test_closed_form_volume_matches_hand_value(family):
    params, hand = HAND[family]
    assert expected_volume(family, **params) == pytest.approx(hand, rel=1e-12)


def test_plate_flange_hand_value_is_the_documented_number():
    assert HAND["plate_flange"][1] == pytest.approx(430523.857, abs=1e-3)


def test_weld_neck_rows_match_cited_page():
    # Class 150 NPS 4 and class 300 NPS 12, as printed on the source pages (inches).
    d = weld_neck_dims("4", 150, unit="in")
    assert (d["od"], d["thickness"], d["bolt_circle"], d["n_bolts"], d["bolt_hole_d"]) == (9.0, 0.88, 7.5, 8, 0.75)
    d = weld_neck_dims("12", 300, unit="in")
    assert (d["od"], d["hub_base_d"], d["hub_weld_d"], d["length_thru_hub"], d["n_bolts"]) == (20.5, 14.75, 12.75, 5.06, 16)
    assert weld_neck_dims("4", 150)["od"] == pytest.approx(228.6)
    assert d["source"].startswith("https://www.wermac.org/")


def test_weld_neck_table_geometry_is_consistent():
    for cls in (150, 300):
        for nps in weld_neck_sizes(cls):
            d = weld_neck_dims(nps, cls, unit="in")
            assert d["od"] > d["bolt_circle"] + d["bolt_hole_d"] > d["hub_base_d"] > d["hub_weld_d"]
            assert d["length_thru_hub"] > d["thickness"]


def test_heavy_hex_nut_rows_match_cited_page():
    d = heavy_hex_nut_dims("1", unit="in")
    assert (d["across_flats"], d["across_corners_max"], d["thickness"], d["thread_d"]) == (1.625, 1.876, 0.9844, 1.0)
    for s in heavy_hex_nut_sizes():
        d = heavy_hex_nut_dims(s, unit="in")
        # The page rounds C to 3 decimals, so allow 0.001 in over the exact hexagon value F * 2 / sqrt(3).
        assert d["across_flats"] < d["across_corners_max"] <= d["across_flats"] * 2 / math.sqrt(3) + 0.001


def test_unknown_size_is_refused():
    with pytest.raises(KeyError):
        weld_neck_dims("4", 600)
    with pytest.raises(KeyError):
        heavy_hex_nut_dims("1/4")


@pytest.mark.parametrize("family", sorted(HAND))
def test_regenerated_solid_volume_matches_hand_value(family):
    pytest.importorskip("build123d")
    from digitalmodel.cad.generators import generate

    params, hand = HAND[family]
    solid = generate(family, **params)
    assert solid.is_valid
    assert solid.volume == pytest.approx(hand, rel=1e-6)


def test_standard_flange_and_nut_build():
    pytest.importorskip("build123d")
    from digitalmodel.cad.generators.families import asme_b16_5_weld_neck, asme_heavy_hex_nut

    flange = asme_b16_5_weld_neck("4", 150, bore=102.3)
    bb = flange.bounding_box()
    assert bb.size.X == pytest.approx(9.0 * 25.4, rel=1e-6)
    assert bb.size.Z == pytest.approx(2.94 * 25.4, rel=1e-6)
    nut = asme_heavy_hex_nut("1")
    assert nut.bounding_box().size.Z == pytest.approx(0.9844 * 25.4, rel=1e-6)


@pytest.mark.parametrize("family,params", [
    ("hex_nut", dict(across_flats=41.275, thickness=25.0, thread_d=25.4, chamfer_d=39.0)),
    ("hex_bolt", dict(d=20.0, length=80.0, head_across_flats=30.0, head_height=13.0, chamfer_d=28.0)),
])
def test_chamfered_fastener_volume_matches_integral(family, params):
    """The 30 deg chamfer has no closed form; expected_volume integrates the hexagon-disc
    intersection area along the chamfer. The chamfer removes less than the corner prism."""
    plain = expected_volume(family, **{k: v for k, v in params.items() if k != "chamfer_d"})
    v = expected_volume(family, **params)
    assert 0.95 * plain < v < plain
    pytest.importorskip("build123d")
    from digitalmodel.cad.generators import generate

    solid = generate(family, **params)
    assert solid.is_valid
    assert solid.volume == pytest.approx(v, rel=1e-6)


def test_countersink_and_tip_chamfer_hand_values():
    """Nut 40 AF x 20, bore 24, 90 deg countersink to 30 at both faces: depth h = (15 - 12) / tan 45 = 3,
    loss per face = pi*3/3*(225 + 180 + 144) - pi*144*3 = 549 pi - 432 pi = 117 pi.
    Bolt d 20, 2 mm 45 deg tip chamfer: loss = pi*100*2 - pi*2/3*(100 + 80 + 64) = (200 - 488/3) pi."""
    plain = (math.sqrt(3) / 2 * 1600 - math.pi * 144) * 20
    nut = dict(across_flats=40, thickness=20, thread_d=24, csk_d=30, csk_angle=90)
    assert expected_volume("hex_nut", **nut) == pytest.approx(plain - 2 * 117 * math.pi, rel=1e-12)
    bolt = dict(d=20, length=80, head_across_flats=30, head_height=13, tip_chamfer=2)
    hand = math.sqrt(3) / 2 * 900 * 13 + math.pi * 100 * 80 - (200 - 488 / 3) * math.pi
    assert expected_volume("hex_bolt", **bolt) == pytest.approx(hand, rel=1e-12)
    pytest.importorskip("build123d")
    from digitalmodel.cad.generators import generate

    assert generate("hex_nut", **nut).volume == pytest.approx(plain - 2 * 117 * math.pi, rel=1e-6)
    assert generate("hex_bolt", **bolt).volume == pytest.approx(hand, rel=1e-6)


@pytest.mark.parametrize("points,radii,length", [
    ([(0, 0, 0), (0, 0, 50)], 0, 50),                                          # straight bar
    ([(0, 0, 0), (30, 0, 0), (30, 30, 0)], 30, 15 * math.pi),                  # elbow only, no straight
    ([(0, 0, 0), (60, 0, 0), (60, 40, 0), (0, 40, 0)], 20, 40 + 20 * math.pi + 40),  # U-bend as two corners
])
def test_pipe_run_length_and_solid(points, radii, length):
    v = expected_volume("pipe_run", od=6, points=points, bend_radii=radii)
    assert v == pytest.approx(math.pi * 9 * length, rel=1e-12)
    pytest.importorskip("build123d")
    from digitalmodel.cad.generators import generate

    solid = generate("pipe_run", od=6, points=points, bend_radii=radii)
    assert solid.is_valid
    assert solid.volume == pytest.approx(v, rel=1e-6)


@pytest.mark.parametrize("kw", [
    dict(points=[(0, 0, 0)]),
    dict(points=[(0, 0, 0), (0, 0, 0)]),
    dict(points=[(0, 0, 0), (10, 0, 0), (10, 10, 0)], bend_radii=20),          # bend longer than its legs
    dict(points=[(0, 0, 0), (10, 0, 0), (0, 0, 0)], bend_radii=1),             # folds back on itself
    dict(points=[(0, 0, 0), (10, 0, 0), (10, 10, 0)], bend_radii=[1, 1]),      # one radius too many
])
def test_pipe_run_refuses_impossible_paths(kw):
    with pytest.raises(ValueError):
        expected_volume("pipe_run", od=2, **kw)


@pytest.mark.parametrize("radii,match", [
    (-20, "bend radius 1 must be finite and at least 0"),
    ([5, -1], "bend radius 2 must be finite and at least 0"),
    (float("nan"), "bend radius 1 must be finite"),
    (float("inf"), "bend radius 1 must be finite"),
])
def test_pipe_run_refuses_a_negative_or_non_finite_bend_radius(radii, match):
    """Review of #5214: a radius of -20 at (100, 0, 0) gave a line ending at (120, 0, 0) and the
    next starting at (100, -20, 0), with a centreline length of 240 that no solid had."""
    points = [(0, 0, 0), (100, 0, 0), (100, 100, 0), (200, 100, 0)]
    if not isinstance(radii, list):
        points = points[:3]
    with pytest.raises(ValueError, match=match):
        expected_volume("pipe_run", od=2, points=points, bend_radii=radii)


@pytest.mark.parametrize("points,radii,match", [
    # First leg 10 long, the 90 deg bend of radius 20 needs 20 of it.
    ([(0, 0, 0), (10, 0, 0), (10, 10, 0)], 20, "leg 1 do not fit"),
    # Middle leg 30 long, the two 90 deg bends of radius 20 need 20 + 20.
    ([(0, 0, 0), (100, 0, 0), (100, 30, 0), (200, 30, 0)], 20, "leg 2 do not fit"),
    # Last leg 10 long after a bend that needs 20.
    ([(0, 0, 0), (100, 0, 0), (100, 10, 0)], 20, "the last bend does not fit"),
])
def test_pipe_run_refuses_a_bend_that_does_not_fit_its_leg(points, radii, match):
    with pytest.raises(ValueError, match=match):
        expected_volume("pipe_run", od=2, points=points, bend_radii=radii)
    # The same path with bends that fit (radius 5: 5 per 90 deg corner) is accepted.
    assert expected_volume("pipe_run", od=2, points=points, bend_radii=5) > 0


@pytest.mark.parametrize("lookup, args", [(weld_neck_dims, ("4", 150)), (heavy_hex_nut_dims, ("1",))])
def test_unsupported_length_unit(lookup, args):
    with pytest.raises(ValueError, match="unit"):
        lookup(*args, unit="cm")


def test_short_padeye_starts_at_base():
    pytest.importorskip("build123d")
    solid = families.padeye(200, 60, 20, 50)
    assert solid.is_valid
    assert len(solid.solids()) == 1
    assert solid.bounding_box().min.Y == pytest.approx(0, abs=1e-6)
    # Only the upper semicircle extends beyond the 200 × 60 rectangle.
    assert solid.volume == pytest.approx((200 * 60 + math.pi * (5000 - 625)) * 20)


def test_tall_lug_overlap_stops_at_circle_intersection():
    # Two overlaps together form the circular segment beyond x = 50.
    segment = 53**2 * math.acos(50 / 53) - 50 * math.sqrt(309)
    expected = 100 * (309 * math.pi / 2 + 2 * 23 * 35 - segment)
    assert families.clamp_segment_volume(100, 106, 100, 20, 35) == pytest.approx(expected)


@pytest.mark.parametrize("circle", [80, 118, 182, 200])
def test_bolt_holes_must_clear_both_edges(circle):
    with pytest.raises(ValueError, match="bolt"):
        families.plate_flange_volume(200, 100, 20, circle, 8, 18)


@pytest.mark.parametrize("y,bore", [(math.nan, 90), (math.inf, 90), (0, 100), (0, 110)])
def test_invalid_pipe_volume(y, bore):
    with pytest.raises(ValueError):
        families.pipe_run_volume(100, [(0, 0, 0), (1000, y, 0)], bore)


@pytest.mark.parametrize("bore", [114.3, 120])
def test_weld_neck_requires_positive_wall(bore):
    with pytest.raises(ValueError, match="bore"):
        expected_volume("weld_neck_flange", **{**HAND["weld_neck_flange"][0], "bore": bore})


@pytest.mark.parametrize("angle", [0, 180, None])
def test_active_countersink_angle(angle):
    with pytest.raises(ValueError, match="csk_angle"):
        families.hex_nut_volume(16, 8, 10, csk_d=12, csk_angle=angle)


@pytest.mark.parametrize("circle", [80, 118, 182, 200])
def test_plate_flange_solid_rejects_bolt_holes_at_or_across_edges(circle):
    with pytest.raises(ValueError, match="bolt holes must clear"):
        families.plate_flange(200, 100, 20, circle, 8, 18)


@pytest.mark.parametrize("edge", ["bore", "od"])
def test_weld_neck_solid_rejects_tangent_bolt_holes(edge):
    pytest.importorskip("build123d")
    params = HAND["weld_neck_flange"][0].copy()
    offset = params["bolt_hole_d"] if edge == "bore" else -params["bolt_hole_d"]
    params["bolt_circle"] = params[edge] + offset
    with pytest.raises(ValueError, match="bolt holes must clear"):
        families.weld_neck_flange(**params)


@pytest.mark.parametrize("bore", [114.3, 120])
def test_weld_neck_solid_requires_positive_wall(bore):
    pytest.importorskip("build123d")
    params = dict(HAND["weld_neck_flange"][0], bore=bore)
    with pytest.raises(ValueError, match="bore must be nonnegative and smaller"):
        families.weld_neck_flange(**params)


@pytest.mark.parametrize("angle", [0, 180, None])
def test_hex_nut_solid_rejects_invalid_active_countersink(angle):
    with pytest.raises(ValueError, match="csk_angle"):
        families.hex_nut(16, 8, 10, csk_d=12, csk_angle=angle)
