"""Assumed ROM 3.1-99 Table 4.2 readings and uncertainty pending verification (#7718)."""

import math

import pytest

from digitalmodel.tug.rom31_beam_coefficients import (
    CURRENT_TRANSVERSE_FACTOR_CURVE,
    beam_coefficients,
    current_transverse_factor,
)


def test_tabulated_points_returned_exactly():
    for ratio, cct, _unc in CURRENT_TRANSVERSE_FACTOR_CURVE:
        out = current_transverse_factor(water_depth_m=ratio * 10.0, draft_m=10.0)
        assert out["value"] == pytest.approx(cct, abs=1e-12)
        assert out["status"] == "assumed"


def test_all_reading_uncertainties():
    for ratio, _, expected in CURRENT_TRANSVERSE_FACTOR_CURVE:
        out = current_transverse_factor(water_depth_m=ratio, draft_m=1)
        assert out["uncertainty"] == expected


@pytest.mark.parametrize("ratio", [5.8, 5.9, 6.0, 6.5, 7.0])
def test_upper_edge_reading_covers_grid_line(ratio):
    out = current_transverse_factor(water_depth_m=ratio, draft_m=1)
    assert out["value"] - out["uncertainty"] <= 1.0


def test_grid_mask_leaves_endpoint_unsampled(tmp_path):
    from PIL import Image, ImageDraw

    from scripts.tug.digitise_rom31_cct import digitise

    path = tmp_path / "grid.png"
    grid = Image.new("L", (141, 141), 255)
    draw = ImageDraw.Draw(grid)
    for i in range(10, 131, 20):
        draw.line((i, 10, i, 130), 0)
        draw.line((10, i, 130, i), 0)
    draw.line((14, 15, 126, 125), 0)
    grid.save(path)
    readings = dict(digitise(path))
    assert readings[6.0] is not None
    assert readings[7.0] is None
    endpoint = current_transverse_factor(water_depth_m=70, draft_m=10)
    assert endpoint["value"] == 1.06
    assert any("assumed endpoint" in gap for gap in endpoint["gaps"])


def test_assumed_curve_values():
    assert current_transverse_factor(water_depth_m=20.0, draft_m=10.0)["value"] == pytest.approx(2.61, abs=0.1)
    assert current_transverse_factor(water_depth_m=30.0, draft_m=10.0)["value"] == pytest.approx(1.67, abs=0.05)
    assert current_transverse_factor(water_depth_m=50.0, draft_m=10.0)["value"] == pytest.approx(1.17, abs=0.05)


def test_curve_decreases_and_stays_in_assumed_range():
    pts = CURRENT_TRANSVERSE_FACTOR_CURVE
    assert all(b[0] > a[0] and b[1] < a[1] for a, b in zip(pts, pts[1:]))
    assert all(1.0 <= p[1] <= 6.0 for p in pts)


def test_linear_interpolation_between_points():
    (x0, y0, _), (x1, y1, _) = CURRENT_TRANSVERSE_FACTOR_CURVE[10:12]
    xm = 0.5 * (x0 + x1)
    out = current_transverse_factor(water_depth_m=xm, draft_m=1.0)
    assert out["value"] == pytest.approx(0.5 * (y0 + y1))


def test_deep_water_is_assumed():
    out = current_transverse_factor(water_depth_m=100.0, draft_m=10.0)
    assert out["value"] == 1.0
    assert out["status"] == "assumed"


def test_shallow_end_not_established():
    out = current_transverse_factor(water_depth_m=11.0, draft_m=10.0)
    assert out["value"] is None
    assert out["status"] == "not established"
    assert any("6.00" in g for g in out["gaps"])


@pytest.mark.parametrize("depth, draft", [(9.0, 10.0), (0.0, 10.0), (10.0, 0.0),
                                          (math.nan, 10.0), (True, 10.0)])
def test_rejects_bad_inputs(depth, draft):
    with pytest.raises(ValueError):
        current_transverse_factor(water_depth_m=depth, draft_m=draft)


def test_beam_coefficients_gap_no_longer_says_untranscribed():
    out = beam_coefficients(wind_lateral_area_m2=5000.0, ship_length_overall_m=300.0,
                            superstructure="centred", loading="full_load",
                            current_transverse_factor=1.67,
                            length_between_perpendiculars_m=285.0, beam_m=45.0, draft_m=14.0)
    assert not any("not transcribed; C_CT" in g for g in out["gaps"])
