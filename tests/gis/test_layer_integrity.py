"""Synthetic feature preservation and cell-centre checks."""
from datetime import timedelta

import numpy as np
import pandas as pd
import pytest

from digitalmodel.gis.io.geojson_handler import GeoJSONHandler as GeoJSON
from digitalmodel.gis.io.geotiff_handler import GeoTIFFHandler
from digitalmodel.gis.io.kml_handler import KMLHandler as KML
from digitalmodel.gis.io.shapefile_handler import ShapefileHandler
from digitalmodel.gis.layers.feature_layer import FeatureLayer
from digitalmodel.gis.layers.raster_layer import RasterLayer
from digitalmodel.gis.layers.temporal_layer import TemporalLayer
from digitalmodel.gis.layers.well_layer import WellLayer


def test_integer_export_and_atomic_failure(tmp_path):
    path = tmp_path / "point.geojson"
    df = pd.DataFrame(dict(longitude=[-90], latitude=[28], depth_m=[40]))
    data = GeoJSON.create_feature_collection(GeoJSON.dataframe_to_features(df))
    GeoJSON.write(data, path)
    assert GeoJSON.read(path)["features"][0]["properties"]["depth_m"] == 40
    saved = path.read_bytes()
    with pytest.raises(TypeError):
        GeoJSON.write({"features": [object()]}, path)
    assert path.read_bytes() == saved


@pytest.mark.parametrize("handler", [GeoJSON, ShapefileHandler, KML, FeatureLayer])
def test_property_collision(handler):
    props = {"longitude": -80, "latitude": 25, "property_longitude": 1}
    point = GeoJSON.create_point_feature(-90, 28, props)
    if handler is FeatureLayer:
        df = handler.from_geojson(GeoJSON.create_feature_collection([point]), "test").data
    else:
        if handler is KML:
            point = dict(geometry_type="Point", coordinates=[(-90, 28)], properties=props)
        df = handler.features_to_dataframe([point])
    assert (df.longitude[0], df.latitude[0]) == (-90, 28)
    assert df.property_longitude[0] == 1
    assert df.property_property_longitude[0] == -80
    assert df.property_latitude[0] == 25


def test_polygon_holes(tmp_path):
    path = tmp_path / "ring.kml"
    path.write_text('<kml xmlns="http://www.opengis.net/kml/2.2"><Placemark><Polygon>'
                    '<outerBoundaryIs><LinearRing><coordinates>0,0 4,0 4,4 0,4 0,0</coordinates>'
                    '</LinearRing></outerBoundaryIs><innerBoundaryIs><LinearRing>'
                    '<coordinates>1,1 1,3 3,3 3,1 1,1</coordinates></LinearRing></innerBoundaryIs>'
                    '</Polygon></Placemark></kml>')
    KML.write_kml(KML.read(path), path)
    assert KML.read(path)[0]["inner_rings"] == [[(1, 1), (1, 3), (3, 3), (3, 1), (1, 1)]]


def test_nan_nodata(monkeypatch):
    values = dict(data=np.array([[10, np.nan], [20, 30]]), bounds=(0, 0, 2, 2), nodata=np.nan)
    layer = RasterLayer(**values)
    stats = layer.statistics()
    assert [stats[k] for k in ("nodata_count", "min", "mean", "max")] == [1, 10, 20, 30]
    assert layer.sample_point(1.5, 1.5) is None
    points = [(.5, 1.5, 10), (.5, .5, 20), (1.5, .5, 30)]
    assert layer.to_xyz_points() == points
    monkeypatch.setattr(GeoTIFFHandler, "read", lambda path: values)
    assert GeoTIFFHandler.to_xyz("sample.tif") == points


def test_area_centroid():
    square = [(0, 0), (4, 0), (4, 4), (0, 4), (0, 0)]
    hole = [(1, 1), (2, 1), (2, 2), (1, 2), (1, 1)]
    for rings, expected in [([square], 2), ([square, hole], (16*2 - 1.5)/15)]:
        frame = GeoJSON.features_to_dataframe([dict(geometry=dict(type="Polygon", coordinates=rings))])
        assert (frame.longitude[0], frame.latitude[0]) == pytest.approx((expected, expected))


def test_temporal_duration():
    df = pd.DataFrame(dict(longitude=[0, 1], latitude=[0, 0], timestamp=["2026-01-01", "2026-01-02"]))
    layer = TemporalLayer(df)
    assert len(layer) == 2 and layer.duration == timedelta(days=1)


def test_extended_data(tmp_path):
    path = tmp_path / "depth.kml"
    point = dict(geometry_type="Point", coordinates=[(-90, 28)], properties={"depth_m": "40"})
    KML.write_kml([point], path)
    assert KML.read(path)[0]["properties"] == {"depth_m": "40"}


def test_depth_screen():
    layer = WellLayer(pd.DataFrame(dict(longitude=[0, 1], latitude=[0, 0],
                                        water_depth_m=[True, 20])), "wells")
    with pytest.raises(ValueError, match="water_depth_m"):
        layer.filter_by_depth_range(0, 2)
    with pytest.raises(ValueError, match="max_depth_m"):
        layer.filter_by_depth_range(0, True)


def test_unbounded_depth_range_keeps_unknown_depth():
    data = pd.DataFrame(dict(longitude=[0, 1], latitude=[0, 0], water_depth_m=[40, None]))
    layer = WellLayer(data, "wells")
    pd.testing.assert_frame_equal(layer.filter_by_depth_range().data, data)
    assert layer.filter_by_depth_range(min_depth_m=40).data.longitude.tolist() == [0]
    assert layer.filter_by_depth_range(max_depth_m=40).data.longitude.tolist() == [0]


@pytest.mark.parametrize("handler", [GeoJSON, ShapefileHandler, KML, FeatureLayer])
def test_collection_property_names(handler):
    features = []
    for lon, lat, props in [
        (np.int32(-90), 28, {"longitude": -80, "depth": None}),
        (-89, 29, {"longitude": -81, "property_longitude": -70, "depth": np.nan}),
    ]:
        if handler is KML:
            features.append(dict(geometry_type="Point", coordinates=[(lon, lat)], properties=props))
        else:
            features.append(GeoJSON.create_point_feature(lon, lat, props))
    for ordered in (features, features[::-1]):
        if handler is FeatureLayer:
            df = handler.from_geojson(GeoJSON.create_feature_collection(ordered), "test").data
        else:
            df = handler.features_to_dataframe(ordered)
        df = df.sort_values("longitude")
        assert df.longitude.tolist() == [-90, -89]
        assert df.property_property_longitude.tolist() == [-80, -81]
        assert pd.isna(df.property_longitude.iloc[0])
        assert df.property_longitude.iloc[1] == -70
        assert df.depth.isna().all()


@pytest.mark.parametrize("handler", [GeoJSON, ShapefileHandler, KML, FeatureLayer])
def test_collection_refuses_invalid_point(handler):
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1),
                np.datetime64("2026-01-01"), 1j, "1", "bad"):
        for coords in ([bad, 0], [0, bad]):
            feature = dict(geometry=dict(type="Point", coordinates=coords))
            with pytest.raises((TypeError, ValueError)):
                if handler is KML:
                    KML.features_to_dataframe([dict(geometry_type="Point", coordinates=[coords])])
                elif handler is FeatureLayer:
                    FeatureLayer.from_geojson({"features": [feature]}, "points")
                else:
                    handler.features_to_dataframe([feature])


def test_feature_layer_distinct_coordinate_names():
    point = GeoJSON.create_point_feature(-90, 28)
    with pytest.raises(ValueError):
        FeatureLayer.from_geojson({"features": [point]}, "points", lon_col="x", lat_col="x")
