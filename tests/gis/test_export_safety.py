"""Synthetic export checks, including the actual OGR data source."""
import ast
import datetime
import json
import math
import sys
import xml.etree.ElementTree as ET
from pathlib import Path
from types import SimpleNamespace

import geopandas as gpd
import numpy as np
import pandas as pd
import pyogrio
import pytest
from shapely.geometry import Point

from digitalmodel.gis.integrations.blender_export import BlenderExporter
from digitalmodel.gis.integrations.google_earth_export import GoogleEarthExporter
from digitalmodel.gis.integrations.plotly_maps import PlotlyMapBuilder
from digitalmodel.gis.integrations.qgis_export import QGISExporter
from digitalmodel.gis.integrations.qgis_script_generator import QGISScriptGenerator
from digitalmodel.gis.integrations.temporal_export import TemporalExporter
from digitalmodel.gis.io.geojson_handler import GeoJSONHandler
from digitalmodel.gis.layers.feature_layer import FeatureLayer
from digitalmodel.gis.layers.temporal_layer import TemporalLayer
from digitalmodel.gis.layers.well_layer import WellLayer


def wells(**columns):
    data = dict(longitude=[-90., -89.], latitude=[28., 28.], well_name=["A", "B"])
    data.update(columns)
    return WellLayer(pd.DataFrame(data), "wells", depth_col="depth_m")


def buffer(monkeypatch, units):
    crs = SimpleNamespace(mapUnits=lambda: units, isValid=lambda: True, isGeographic=lambda: units == "degrees")
    layer = SimpleNamespace(crs=lambda: crs, isValid=lambda: True)
    core = SimpleNamespace(QgsVectorLayer=lambda *args: layer,
                           Qgis=SimpleNamespace(DistanceUnit=SimpleNamespace(Meters="m")))
    params = {}
    monkeypatch.setitem(sys.modules, "qgis", SimpleNamespace(core=core))
    monkeypatch.setitem(sys.modules, "qgis.core", core)
    monkeypatch.setitem(sys.modules, "processing", SimpleNamespace(
        run=lambda name, args: params.update(args) or args))
    script = QGISScriptGenerator.generate_buffer_analysis_script("wells.geojson", 100, "out.gpkg")
    exec(script, {})
    return params


@pytest.mark.parametrize("units", ["degrees", "ft"])
def test_metric_crs(monkeypatch, units):
    with pytest.raises(ValueError, match="metre"):
        buffer(monkeypatch, units)


def test_minimum_clearance(monkeypatch):
    params = buffer(monkeypatch, "m")
    # Regular polygon apothem and area, four quadrants.
    n, radius = 4 * params["SEGMENTS"], params["DISTANCE"]
    assert radius * math.cos(math.pi/n) >= 100
    assert n * radius**2 * math.sin(2*math.pi/n) / 2 == pytest.approx(math.pi * 100**2, rel=.001)


def test_project_features(tmp_path):
    layer = wells()
    inline = ET.fromstring(QGISExporter.generate_project(layer))
    assert inline.findtext(".//provider") == "ogr"
    points = pyogrio.read_dataframe(inline.findtext(".//datasource"))
    assert list(zip(points.geometry.x, points.geometry.y)) == [(-90, 28), (-89, 28)]
    project = QGISExporter.write_project(layer, tmp_path / "points.qgs")
    root = ET.parse(project)
    assert root.findtext(".//provider") == "ogr"
    path, table = root.findtext(".//datasource").split("|layername=")
    assert path.endswith(".gpkg")
    points = gpd.read_file(tmp_path / path, layer=table)
    assert list(zip(points.geometry.x, points.geometry.y)) == [(-90, 28), (-89, 28)]
    assert points.well_name.tolist() == ["A", "B"]


def test_project_crs(tmp_path):
    layer = wells(longitude=np.array([-90, -89], dtype=np.int32))
    saved = ET.parse(QGISExporter.write_project(layer, tmp_path / "wells.qgs"))
    inline = ET.fromstring(QGISExporter.generate_project(layer))
    for root in (saved, inline):
        assert root.findtext("properties/SpatialRefSys/ProjectionsEnabled") == "1"
        assert root.findtext("projectCrs/spatialrefsys/authid") == "EPSG:4326"
        assert root.findtext(".//maplayer/srs/spatialrefsys/authid") == "EPSG:4326"


@pytest.mark.parametrize("attribute", [None, Point(-80, 25), "POINT (-80 25)"])
def test_project_geometry_property(tmp_path, attribute):
    feature = {
        "type": "Feature",
        "geometry": {"type": "Point", "coordinates": [-90, 28]},
        "properties": {"geometry": attribute, "property_geometry": "original"},
    }
    layer = FeatureLayer.from_geojson({"type": "FeatureCollection", "features": [feature]}, "wells")
    project = QGISExporter.write_project(layer, tmp_path / "points.qgs")
    path, table = ET.parse(project).findtext(".//datasource").split("|layername=")
    saved = gpd.read_file(project.parent / path, layer=table)
    inline = ET.fromstring(QGISExporter.generate_project(layer)).findtext(".//datasource")
    for points in (saved, pyogrio.read_dataframe(inline)):
        assert points.geometry.tolist() == [Point(-90, 28)]
        assert points["property_geometry"].tolist() == ["original"]
        value = points["property_property_geometry"].iloc[0]
        assert pd.isna(value) if attribute is None else value == str(attribute)
    assert layer.data["geometry"].iloc[0] == attribute


def test_project_dataframe_geometry_text(tmp_path):
    data = pd.DataFrame({"longitude": [-90.0], "latitude": [28.0], "geometry": ["survey A"]})
    project = QGISExporter.write_project(FeatureLayer(data, "wells"), tmp_path / "points.qgs")
    path, table = ET.parse(project).findtext(".//datasource").split("|layername=")
    saved = gpd.read_file(project.parent / path, layer=table)
    assert saved.geometry.tolist() == [Point(-90, 28)]
    assert saved["property_geometry"].tolist() == ["survey A"]


def test_project_empty_geometry_property(tmp_path):
    layer = wells(geometry=[None, None]).filter(pd.Series([False, False]))
    project = QGISExporter.write_project(layer, tmp_path / "empty.qgs")
    path, table = ET.parse(project).findtext(".//datasource").split("|layername=")
    saved = gpd.read_file(project.parent / path, layer=table)
    assert saved.empty and "property_geometry" in saved


@pytest.mark.parametrize(("names", "fields"), [
    (["geom"], ["property_geom"]),
    (["fid"], ["property_fid"]),
    (["FID"], ["property_FID"]),
    (["Name", "name"], ["Name", "property_name"]),
    (["Name", "Name"], ["Name", "property_Name"]),
    (["GeOm", "PROPERTY_geom", "Geometry"],
     ["property_property_GeOm", "PROPERTY_geom", "property_Geometry"]),
])
def test_project_field_names(tmp_path, names, fields):
    data = wells(latitude=[28, 29]).data
    expected = {}
    for index, name in enumerate(names):
        values = np.array([1, 1], dtype=np.int32) if name == "FID" else [f"a{index}", f"b{index}"]
        data.insert(len(data.columns), name, values, allow_duplicates=True)
        expected[fields[index]] = list(values)
    layer = FeatureLayer(data, "wells")
    project = QGISExporter.write_project(layer, tmp_path / "points.qgs")
    path, table = ET.parse(project).findtext(".//datasource").split("|layername=")
    saved = gpd.read_file(project.parent / path, layer=table)
    inline = ET.fromstring(QGISExporter.generate_project(layer)).findtext(".//datasource")
    for points in (saved, pyogrio.read_dataframe(inline)):
        assert points.geometry.tolist() == [Point(-90, 28), Point(-89, 29)]
        for field, values in expected.items():
            assert points[field].tolist() == values
    pd.testing.assert_frame_equal(layer.data, data)


def test_inline_points_without_attributes():
    layer = FeatureLayer(wells().data.drop(columns="well_name"), "points")
    source = ET.fromstring(QGISExporter.generate_project(layer)).findtext(".//datasource")
    assert pyogrio.read_dataframe(source).geometry.tolist() == [Point(-90, 28), Point(-89, 28)]


def test_failed_package_write_keeps_previous_project(tmp_path, monkeypatch):
    project = QGISExporter.write_project(wells(), tmp_path / "points.qgs")
    before = {path: path.read_bytes() for path in tmp_path.iterdir()}

    def fail_after_create(frame, package, **kwargs):
        package.write_bytes(b"partial")
        raise OSError("write failed")

    monkeypatch.setattr(gpd.GeoDataFrame, "to_file", fail_after_create)
    with pytest.raises(OSError, match="write failed"):
        QGISExporter.write_project(wells(), project)
    assert {path: path.read_bytes() for path in tmp_path.iterdir()} == before


def test_failed_xml_write_keeps_previous_project(tmp_path, monkeypatch):
    project = QGISExporter.write_project(wells(), tmp_path / "points.qgs")
    before = {path: path.read_bytes() for path in tmp_path.iterdir()}

    def fail_after_truncation(path, text, **kwargs):
        with path.open("w", encoding="utf-8") as stream:
            stream.write("partial")
            raise OSError("disk full")

    monkeypatch.setattr(Path, "write_text", fail_after_truncation)
    with pytest.raises(OSError, match="disk full"):
        QGISExporter.write_project(wells(longitude=[-80, -79]), project)
    assert {path: path.read_bytes() for path in tmp_path.iterdir()} == before


@pytest.mark.parametrize("column", ["longitude", "latitude"])
def test_export_coordinate_domain(tmp_path, column):
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.inf, 1j,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad", 181):
        layer = wells(timestamp=["2026-01-01", "2026-01-02"],
                      **{column: pd.Series([np.int32(1), bad], dtype=object)})
        for export in (TemporalExporter.export_temporal_kml, TemporalExporter.export_animated_geojson):
            with pytest.raises((TypeError, ValueError), match=column):
                export(layer, tmp_path / "bad")
        with pytest.raises((TypeError, ValueError), match=column):
            QGISExporter.write_project(layer, tmp_path / "bad.qgs")
        with pytest.raises((TypeError, ValueError), match=column):
            QGISExporter.generate_project(layer)
        with pytest.raises((TypeError, ValueError), match=column):
            GeoJSONHandler.dataframe_to_features(layer.data)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("duplicate", ["longitude", "latitude", "depth"])
def test_geojson_duplicate_columns_keep_destination(tmp_path, duplicate):
    path = tmp_path / "wells.geojson"
    GeoJSONHandler.write(wells().to_geojson(), path)
    before = path.read_bytes()
    data = pd.DataFrame({"longitude": [-90], "latitude": [28], "depth": [40]})
    data.insert(3, duplicate, [150 if duplicate == "depth" else -80], allow_duplicates=True)
    with pytest.raises(ValueError, match="duplicate"):
        features = GeoJSONHandler.dataframe_to_features(data)
        GeoJSONHandler.write(GeoJSONHandler.create_feature_collection(features), path)
    assert path.read_bytes() == before


def test_geojson_requires_distinct_axes_and_string_keys():
    data = wells().data
    with pytest.raises(ValueError, match="distinct"):
        GeoJSONHandler.dataframe_to_features(data, lat_col="longitude")
    data[1], data["1"] = 40, 150
    with pytest.raises(ValueError, match="string"):
        GeoJSONHandler.dataframe_to_features(data)


@pytest.mark.parametrize("column", ["x", "y"])
def test_geojson_custom_axes(tmp_path, column):
    data = pd.DataFrame({"x": [-180, 180], "y": [-90, 90]}, dtype=np.int32)
    data["depth"] = np.nan
    features = GeoJSONHandler.dataframe_to_features(data, "x", "y")
    collection = GeoJSONHandler.create_feature_collection(features)
    path = GeoJSONHandler.write(collection, tmp_path / "wells.geojson")
    saved = GeoJSONHandler.read(path)["features"]
    assert [f["geometry"]["coordinates"] for f in saved] == [[-180, -90], [180, 90]]
    assert [f["properties"] for f in saved] == [{"depth": None}, {"depth": None}]
    data[column] = np.nan
    with pytest.raises(ValueError, match=column):
        GeoJSONHandler.dataframe_to_features(data, "x", "y")


def test_geojson_blank_depth(tmp_path):
    layer = wells(depth_m=[40, None])
    path = GeoJSONHandler.write(layer.to_geojson(), tmp_path / "wells.geojson")
    features = GeoJSONHandler.read(path)["features"]
    assert [f["properties"]["depth_m"] for f in features] == [40, None]
    assert gpd.read_file(path).well_name.tolist() == ["A", "B"]


def test_empty_project(tmp_path):
    layer = wells(depth_m=[40, 50]).filter_by_depth_range(min_depth_m=100)
    project = QGISExporter.write_project(layer, tmp_path / "empty.qgs")
    root = ET.parse(project)
    path, table = root.findtext(".//datasource").split("|layername=")
    points = gpd.read_file(tmp_path / path, layer=table)
    assert points.empty and "well_name" in points and points.crs.to_epsg() == 4326
    assert pyogrio.read_info(tmp_path / path, layer=table)["geometry_type"] == "Point"
    extent = {el.tag: float(el.text) for el in root.findall(".//mapcanvas/*")}
    assert extent == {"xmin": -180, "ymin": -90, "xmax": 180, "ymax": 90}


def records(layer):
    tree = ast.parse(BlenderExporter.generate_well_script(layer))
    return next(ast.literal_eval(node.value) for node in tree.body
                if isinstance(node, ast.Assign) and node.targets[0].id == "WELLS")


def test_dateline():
    a, b = records(wells(longitude=[179.99, -179.99], latitude=[0., 0.]))
    # WGS84 equatorial arc, allow UTM scale distortion.
    assert math.hypot(a["bx"]-b["bx"], a["by"]-b["by"]) == pytest.approx(
        6378.137 * math.radians(.02), rel=.002)


def test_water_depth_alias():
    a, b = records(wells(depth_m=[150, None]))
    assert a["water_depth_m"] == 150
    assert "water_depth_m" not in b


@pytest.mark.parametrize("export", [TemporalExporter.export_temporal_kml,
                                    TemporalExporter.export_animated_geojson])
def test_dropout(export, tmp_path):
    with pytest.raises(ValueError, match="timestamp"):
        export(wells(timestamp=["2025-01-01", None]), tmp_path / "out")


@pytest.mark.parametrize("reverse", [False, True])
def test_mixed_timestamp_precision(tmp_path, reverse):
    timestamps = ["2026-01-01", "2026-01-02T06:30:00"]
    layer = wells(timestamp=timestamps[::-1] if reverse else timestamps,
                  longitude=np.array([-90, -89], dtype=np.int32))
    kml = TemporalExporter.export_temporal_kml(layer, tmp_path / "events.kml")
    times = ["2026-01-01T00:00:00", "2026-01-02T06:30:00"]
    expected = times[::-1] if reverse else times
    assert [node.text for node in ET.parse(kml).iterfind(".//{*}when")] == expected
    path = TemporalExporter.export_animated_geojson(layer, tmp_path / "events.json")
    features = json.loads(path.read_text())["frames"][0]["features"]["features"]
    # Grouping can sort the features by time. Each time must stay with its well.
    assert {f["properties"]["well_name"]: f["properties"]["timestamp"] for f in features} == {
        "A": expected[0], "B": expected[1],
    }


def test_mixed_temporal_layer_precision():
    data = wells(timestamp=["2026-01-02T06:30:00.125", "2026-01-01"]).data
    assert TemporalLayer(data).duration == datetime.timedelta(days=1, hours=6, minutes=30,
                                                             milliseconds=125)


@pytest.mark.parametrize("timestamps", [
    ["13.01.2026", "12.01.2026"],
    ["13/01/2026", "12/01/2026"],
    ["12/01/2026", "13/01/2026"],
    ["2026-01-13", "12.01.2026"],
    ["2026-01-13", "06:30"],
    ["2026-01-13", "today"],
    ["2026-01-13", np.int32(2026)],
])
@pytest.mark.parametrize("target", ["kml", "frames", "layer"])
def test_refuse_ambiguous_timestamps(tmp_path, timestamps, target):
    layer = wells(timestamp=timestamps)
    with pytest.raises(ValueError, match="timestamp"):
        if target == "kml":
            TemporalExporter.export_temporal_kml(layer, tmp_path / "events.kml")
        elif target == "frames":
            TemporalExporter.export_animated_geojson(layer, tmp_path / "events.json", freq="MS")
        else:
            TemporalLayer(layer.data)
    assert not list(tmp_path.iterdir())


def test_temporal_layer_requires_timestamp_column():
    with pytest.raises(ValueError, match="timestamp"):
        TemporalLayer(wells().data)


@pytest.mark.parametrize("column", ["longitude", "latitude"])
def test_temporal_layer_requires_finite_coordinates(column):
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.inf, 1j,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad"):
        data = wells(timestamp=["2026-01-01", "2026-01-02"],
                     **{column: pd.Series([np.int32(1), bad], dtype=object)}).data
        with pytest.raises(ValueError, match=column):
            TemporalLayer(data)


def test_numeric_timestamps_preserve_nanoseconds():
    start = pd.Timestamp("2026-01-01").value
    for ticks in (np.array([0, 1], dtype=np.int32), [start, start + 1]):
        layer = TemporalLayer(wells(timestamp=ticks).data)
        assert [stamp.value for stamp in layer.data.timestamp] == list(ticks)


@pytest.mark.parametrize("export", [TemporalExporter.export_temporal_kml,
                                    TemporalExporter.export_animated_geojson])
def test_timestamp_domain(export, tmp_path):
    for columns in ({}, {"timestamp": [None, None]}, {"timestamp": [np.nan, np.nan]},
                    {"timestamp": ["2026-01-01", pd.NaT]},
                    {"timestamp": ["2026-01-01", "invalid"]},
                    {"timestamp": [False, np.bool_(True)]},
                    {"timestamp": [1, np.inf]}, {"timestamp": [1, 1j]},
                    {"timestamp": pd.Series([1, np.ma.masked], dtype=object)},
                    {"timestamp": np.array([0, np.iinfo(np.uint64).max], dtype=np.uint64)},
                    {"timestamp": [np.timedelta64(1, "s"), np.timedelta64(2, "s")]}):
        with pytest.raises(ValueError, match="timestamp"):
            export(wells(**columns), tmp_path / "out")
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("dtype", ["object", "string"])
def test_unknown_status(dtype):
    layer = wells(status=pd.Series(["active", None], dtype=dtype))
    fig = PlotlyMapBuilder.scatter_map(layer, color_column="status")
    assert {trace.name: list(trace.lon) for trace in fig.data} == {"active": [-90], "unknown": [-89]}


@pytest.mark.parametrize("point", [(-89, 91), (181, 0), (math.nan, 0)])
def test_route_bounds(tmp_path, point):
    path = tmp_path / "line.kml"
    with pytest.raises(ValueError):
        GoogleEarthExporter.export_pipeline_routes([dict(name="A", coordinates=[(-90, 28), point])], path)
    assert not path.exists()


def test_inline_attribute_types():
    # Temporal values were written as text on main; missing values stay null (second reader R2-3).
    layer = wells(longitude=[-90.], latitude=[28.], well_name=["A"],
                  survey=[datetime.date(2026, 1, 1)], start=[datetime.time(6, 30)],
                  stamp=[datetime.datetime(2026, 1, 1, 6, 30)], count=[np.int32(3)],
                  depth_m=[np.nan], flag=[np.bool_(True)], when=[pd.NaT])
    source = ET.fromstring(QGISExporter.generate_project(layer)).findtext(".//datasource")
    properties = json.loads(source)["features"][0]["properties"]
    assert properties["survey"] == "2026-01-01"
    assert properties["start"] == "06:30:00"
    assert properties["stamp"] == "2026-01-01T06:30:00"
    assert properties["count"] == 3
    assert properties["depth_m"] is None and properties["when"] is None
    assert properties["flag"] is True


def test_inline_infinite_attribute():
    with pytest.raises(ValueError, match="infinite"):
        QGISExporter.generate_project(wells(depth_m=[np.inf, 1.]))
