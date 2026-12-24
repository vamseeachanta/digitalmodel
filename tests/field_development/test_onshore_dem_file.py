# ABOUTME: Tests for the dem_file terrain source (#1531): ESRI ASCII grid and GeoTIFF.
# ABOUTME: Offline only; a tiny bundled .asc grid and GeoTIFFs written in tmp_path.
"""Tests for ``terrain.kind: dem_file`` in digitalmodel.field_development."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest
from PIL import Image, TiffImagePlugin

from digitalmodel.field_development.onshore_layout import build_terrain

DATA = Path(__file__).parent / "data"
# tiny_dem.asc: plane z = 100 + x/10 + 30*y/100 on posts x = 0, 100, 200 and
# y = 0, 100; DEM files store the north (largest y) row first.
EXTENT = {"x_min_m": 0, "x_max_m": 200, "y_min_m": 0, "y_max_m": 100}


def _spec(path, **extra):
    return {"kind": "dem_file", "path": str(path), **EXTENT, **extra}


def _write_tif(path, rows, nodata=None):
    info = TiffImagePlugin.ImageFileDirectory_v2()
    if nodata is not None:
        info[42113] = nodata  # GDAL_NODATA, an ASCII tag
        info.tagtype[42113] = 2
    Image.fromarray(np.asarray(rows, dtype=np.float32), mode="F").save(path, tiffinfo=info)
    return path


def test_ascii_grid_north_row_first_and_bilinear():
    terrain = build_terrain(_spec("tiny_dem.asc"), DATA)
    assert terrain.source == "dem_file:tiny_dem.asc"
    assert terrain.elevation_at(0.0, 0.0) == pytest.approx(100.0)
    assert terrain.elevation_at(0.0, 100.0) == pytest.approx(130.0)
    assert terrain.elevation_at(150.0, 50.0) == pytest.approx(130.0)


def test_geotiff_float_band(tmp_path):
    _write_tif(tmp_path / "dem.tif", [[130, 140, 150], [100, 110, 120]])
    terrain = build_terrain(_spec("dem.tif"), tmp_path)
    assert terrain.elevation_at(200.0, 0.0) == pytest.approx(120.0)
    assert terrain.elevation_at(150.0, 50.0) == pytest.approx(130.0)


@pytest.mark.parametrize("cells", ["130 -9999 150", "130 nan 150"])
def test_ascii_grid_nodata_or_nan_refused(tmp_path, cells):
    text = (DATA / "tiny_dem.asc").read_text().replace("130 140 150", cells)
    (tmp_path / "g.asc").write_text(text)
    with pytest.raises(ValueError, match="NODATA|elevations must be finite"):
        build_terrain(_spec("g.asc"), tmp_path)


def test_geotiff_nodata_refused(tmp_path):
    _write_tif(tmp_path / "d.tif", [[1, -9999], [1, 1]], nodata="-9999")
    with pytest.raises(ValueError, match="NODATA"):
        build_terrain(_spec("d.tif"), tmp_path)


@pytest.mark.parametrize(
    "body,match",
    [
        ("130 140\n100 110 120\n", "expected 6 cells"),  # a cell missing
        ("130 140 150\n100 110 120 7\n", "expected 6 cells"),  # one too many
        ("130 abc 150\n100 110 120\n", "malformed"),
    ],
)
def test_ascii_grid_malformed_refused(tmp_path, body, match):
    header = "".join((DATA / "tiny_dem.asc").read_text().splitlines(True)[:6])
    (tmp_path / "g.asc").write_text(header + body)
    with pytest.raises(ValueError, match=match):
        build_terrain(_spec("g.asc"), tmp_path)


def test_ascii_grid_missing_header_refused(tmp_path):
    (tmp_path / "g.asc").write_text("ncols 3\n130 140 150\n100 110 120\n")
    with pytest.raises(ValueError, match="nrows"):
        build_terrain(_spec("g.asc"), tmp_path)


@pytest.mark.parametrize(
    "key,value",
    [
        ("x_max_m", True),
        ("x_max_m", np.bool_(True)),
        ("x_max_m", float("nan")),
        ("x_max_m", None),
        ("x_max_m", "200"),
        ("x_max_m", complex(200, 0)),
        ("x_max_m", np.timedelta64(200, "s")),
        ("x_max_m", np.ma.masked_array(200.0, mask=True)),
        ("x_max_m", 0),  # not above x_min_m
        ("y_min_m", 100),  # not below y_max_m
    ],
)
def test_bad_extent_refused(key, value):
    with pytest.raises((TypeError, ValueError), match=f"terrain.{key}"):
        build_terrain(_spec("tiny_dem.asc", **{key: value}), DATA)


def test_numpy_integer_extent_accepted():
    spec = _spec("tiny_dem.asc", x_max_m=np.int32(200), y_max_m=np.int64(100))
    assert build_terrain(spec, DATA).elevation_at(200.0, 100.0) == pytest.approx(150.0)


def test_unsupported_suffix_and_missing_path_refused(tmp_path):
    (tmp_path / "g.xyz").write_text("1 2 3\n")
    with pytest.raises(ValueError, match="suffix"):
        build_terrain(_spec("g.xyz"), tmp_path)
    with pytest.raises(ValueError, match="path"):
        build_terrain({"kind": "dem_file", **EXTENT}, tmp_path)


def test_single_post_axis_refused(tmp_path):
    (tmp_path / "g.asc").write_text(
        "ncols 3\nnrows 1\nxllcorner 0\nyllcorner 0\ncellsize 1\n1 2 3\n"
    )
    with pytest.raises(ValueError, match="2 x 2"):
        build_terrain(_spec("g.asc"), tmp_path)
