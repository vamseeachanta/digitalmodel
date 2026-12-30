"""Beam-by-beam yaw lines past a seabed feature, and yaw from them, #2955."""

from math import isclose, radians, tan

import numpy as np
import pytest

from digitalmodel.subsea.survey_qa.yaw_lines import (
    FeatureLine,
    estimate_yaw_from_lines,
    feature_x,
    feature_yaw_line,
)

DEPTH, YAW = 20.0, 1.5  # issue #2955 worked example: yaw 1.5 deg
BEAMS = tuple(0.5 * k for k in range(-40, 41))  # -20 m to +20 m, 0.5 m steps
PINGS = tuple(0.1 * k for k in range(-150, 151))  # -15 m to +15 m, 0.1 m steps


def line(line_y, sign=1, yaw=YAW, pings=PINGS, fx=0.0, **kw):
    return feature_yaw_line(DEPTH, yaw, sign, line_y, pings, BEAMS, feature_x_m=fx,
                            feature_y_m=0.0, height_m=1.0, radius_m=1.0, **kw)


def test_generator_writes_the_planar_yaw_model():
    one = feature_yaw_line(DEPTH, YAW, 1, -15.0, (-1.0, 0.0, 1.0), (15.0,),
                           feature_x_m=0.0, feature_y_m=0.0, height_m=1.0, radius_m=1.0)
    # Hand value: tan(1.5 deg) = 0.0261859, so ping 0 at beam 15 m truly lies at
    # x = 15 * 0.0261859 = 0.392789 m, and z = 20 - exp(-0.392789**2 / 2)
    # = 20 - 0.925759 = 19.074241 m.
    assert isclose(one.depth_m[1, 0], 19.074241, rel_tol=1e-7)


@pytest.mark.parametrize("sign", [1, -1])
@pytest.mark.parametrize("yaw", [YAW, -YAW, 0.0, 10.0])
def test_yaw_is_recovered_from_outer_beams(sign, yaw):
    # The feature lies in the starboard outer beam of one line, port of the other.
    first, second = line(-15.0 * sign, sign, yaw), line(15.0 * sign, sign, yaw)
    assert isclose(estimate_yaw_from_lines(first, second), yaw, rel_tol=1e-9, abs_tol=1e-12)
    assert isclose(estimate_yaw_from_lines(second, first), yaw, rel_tol=1e-9, abs_tol=1e-12)


def test_feature_x_is_the_reported_shift():
    x, w = feature_x(line(-15.0))
    assert w == 15.0
    assert isclose(x, -15.0 * tan(radians(YAW)), rel_tol=1e-9)


def test_map_scale_origin_gives_the_same_yaw():
    pings = tuple(500_000.0 + 0.1 * k for k in range(-150, 151))
    first, second = (line(y, pings=pings, fx=500_000.0) for y in (-15.0, 15.0))
    # Measured: rel error -4.7e-11 at 500 km, from float spacing of the ping grid.
    assert isclose(estimate_yaw_from_lines(first, second), YAW, rel_tol=1e-9)


def test_numpy_scalar_types():
    first = feature_yaw_line(np.float32(DEPTH), np.float64(YAW), np.int32(1), np.int64(-15),
                             np.array(PINGS), list(BEAMS), feature_x_m=np.int8(0),
                             feature_y_m=0, height_m=np.float32(1), radius_m=1)
    assert isclose(estimate_yaw_from_lines(first, line(15.0)), YAW, rel_tol=1e-9)


def test_feature_at_the_first_or_last_ping_is_refused():
    # Line at y = -15 sees the feature in beam 15, reported at fx - 15*tan(yaw):
    # these put the reported peak exactly on the first and on the last ping.
    lever = 15.0 * tan(radians(YAW))
    # One ping in is enough for an isolated, fully covered peak, but not a cropped tail.
    assert feature_x(FeatureLine(1, [0, 1, 2], [15], [[20], [19], [20]])) == (1, 15)
    with pytest.raises(ValueError, match="coverage"):
        feature_x(line(-15.0, fx=PINGS[1] + lever))
    for fx in (PINGS[0] + lever, PINGS[-1] + lever, PINGS[0] - 5.0, PINGS[-1] + 5.0):
        with pytest.raises(ValueError, match="first or last ping"):
            feature_x(line(-15.0, fx=fx))


@pytest.mark.parametrize("fx", [-14.5, 14.5])
def test_interior_peak_with_truncated_shoal_is_refused(fx):
    # At -14.5 m the 1.5 degree example would give only 0.752446 degrees.
    with pytest.raises(ValueError, match="coverage"):
        estimate_yaw_from_lines(line(-15, fx=fx), line(15, fx=fx))


@pytest.mark.parametrize("missing", [(1.5,), (-1.5, 1.5)])
def test_missing_pings_cannot_bias_centroid(missing):
    pings = tuple(x for x in PINGS if x not in missing)
    with pytest.raises(ValueError, match="spacing"):
        estimate_yaw_from_lines(line(-15, pings=pings), line(15, pings=pings))


def test_last_ping_tied_for_peak_is_refused():
    with pytest.raises(ValueError, match="first or last ping"):
        feature_x(FeatureLine(1, [0, 1, 2], [15], [[20], [19], [19]]))


@pytest.mark.parametrize("height", [2.0, 2.02])
def test_crest_between_pings_must_be_submerged(height):
    with pytest.raises(ValueError, match="height_m"):
        feature_yaw_line(2, 0, 1, -1.5, [0, 0.5, 1], [1.5], feature_x_m=0.25,
                         feature_y_m=0, height_m=height, radius_m=1)


def test_flat_lines_and_mixed_headings_are_refused():
    flat = FeatureLine(1, PINGS, BEAMS, np.full((len(PINGS), len(BEAMS)), DEPTH))
    with pytest.raises(ValueError, match="no feature"):
        feature_x(flat)
    with pytest.raises(ValueError, match="share a heading"):
        estimate_yaw_from_lines(line(-15.0), line(15.0, -1))
    with pytest.raises(ValueError, match="distinct"):
        estimate_yaw_from_lines(line(-15.0), line(-15.0))
    with pytest.raises(ValueError, match="FeatureLine"):
        estimate_yaw_from_lines(line(-15.0), None)


@pytest.mark.parametrize("bad", [np.nan, None, True, np.bool_(True), 1j, "1",
                                 np.timedelta64(1, "s"), np.datetime64("2026-01-01")])
@pytest.mark.parametrize("name", ["depth_m", "yaw_deg", "heading_sign", "line_y_m",
                                  "feature_x_m", "feature_y_m", "height_m", "radius_m"])
def test_bad_scalars_are_refused(name, bad):
    kw = dict(depth_m=DEPTH, yaw_deg=YAW, heading_sign=1, line_y_m=-15.0, ping_x_m=PINGS,
              beams_m=BEAMS, feature_x_m=0.0, feature_y_m=0.0, height_m=1.0, radius_m=1.0)
    kw[name] = bad
    with pytest.raises(ValueError):
        feature_yaw_line(**kw)


@pytest.mark.parametrize("pings", [(0.0, 0.1), (0.0, 0.1, 0.1), (0.2, 0.1, 0.0),
                                   (0.0, np.nan, 0.2), np.ma.masked_array([0.0, 0.1, 0.2],
                                                                          [0, 1, 0]),
                                   (0.0, True, 2.0), np.zeros((3, 1))])
def test_bad_ping_positions_are_refused(pings):
    with pytest.raises(ValueError):
        line(-15.0, pings=pings)


@pytest.mark.parametrize("kw", [dict(yaw=90.0), dict(yaw=-90.0)])
def test_limits_are_refused(kw):
    with pytest.raises(ValueError):
        line(-15.0, **kw)
    with pytest.raises(ValueError, match="positive"):  # height equal to depth: z = 0
        feature_yaw_line(DEPTH, YAW, 1, 0.0, PINGS, (0.0,), feature_x_m=0.0,
                         feature_y_m=0.0, height_m=DEPTH, radius_m=1.0)
    with pytest.raises(ValueError):
        feature_yaw_line(DEPTH, YAW, 1, 0.0, PINGS, (0.0, 0.0), feature_x_m=0.0,
                         feature_y_m=0.0, height_m=1.0, radius_m=1.0)


@pytest.mark.parametrize("cell", [np.nan, 0.0, -1.0, True])
def test_bad_depth_cells_are_refused(cell):
    grid = np.full((3, 1), DEPTH).tolist()
    grid[1][0] = cell
    with pytest.raises(ValueError):
        FeatureLine(1, (0.0, 0.1, 0.2), (0.0,), grid)


def test_raw_bytes_are_not_feature_depths():
    # A one-byte change would invent a 50 - 49 = 1 m shoal at ping 1.
    rows = [bytearray(b"22"), bytearray(b"12"), bytearray(b"22")]
    with pytest.raises(ValueError, match="depth_m"):
        FeatureLine(1, [0, 1, 2], [-1, 1], rows)


@pytest.mark.parametrize("bad", [None, True, "1", []])
def test_feature_x_requires_a_line(bad):
    with pytest.raises(ValueError, match="FeatureLine"):
        feature_x(bad)
