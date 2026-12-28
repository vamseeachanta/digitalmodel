"""QGIS project file and style definition generators for well layer data.

Generates ``.qgs`` QGIS project files and ``.qml`` style definition files
from a :class:`~digitalmodel.gis.layers.feature_layer.FeatureLayer` (or
:class:`~digitalmodel.gis.layers.well_layer.WellLayer`).  The generated
files are valid XML and can be validated with :mod:`xml.etree.ElementTree`
without requiring a QGIS installation.

Generated XML uses inline GeoJSON. Saved projects reference a companion
GeoPackage written with GeoPandas. No QGIS runtime is needed.
"""

from __future__ import annotations

import datetime as _dt
import json
import math
import uuid
import xml.etree.ElementTree as ET
from pathlib import Path
from typing import TYPE_CHECKING

from digitalmodel.common.validate import finite_values
from digitalmodel.gis.io.geojson_handler import GeoJSONHandler

if TYPE_CHECKING:
    import pandas as pd

    from digitalmodel.gis.layers.feature_layer import FeatureLayer


def _json_property(value: object) -> object:
    """Return a JSON-encodable copy of one feature attribute (#8938).

    Missing values (None, NaN, NaT, pandas NA) become JSON null. Dates, times,
    datetimes and NumPy datetimes are written as ISO 8601 text, durations as
    ISO 8601 durations, NumPy numbers and booleans as JSON numbers and
    booleans. An infinite number has no JSON form and raises ValueError. Any
    other object is written as its text, as the earlier inline layer did.
    """
    import numpy as np
    import pandas as pd

    if value is None or value is pd.NaT or value is pd.NA:
        return None
    if isinstance(value, (bool, np.bool_)):
        return bool(value)
    if isinstance(value, (np.datetime64, np.timedelta64)):
        if np.isnat(value):
            return None
        value = pd.Timestamp(value) if isinstance(value, np.datetime64) else pd.Timedelta(value)
    if isinstance(value, (_dt.datetime, _dt.date, _dt.time)):
        return value.isoformat()
    if isinstance(value, _dt.timedelta):
        return pd.Timedelta(value).isoformat()
    if isinstance(value, (int, np.integer)):
        return int(value)
    if isinstance(value, (float, np.floating)):
        number = float(value)
        if math.isnan(number):
            return None
        if math.isinf(number):
            raise ValueError(f"feature attribute {value!r} is infinite and has no JSON form")
        return number
    if isinstance(value, str):
        return value
    return str(value)


def _project_data(layer: FeatureLayer) -> tuple[pd.Series, pd.Series, dict[str, pd.Series]]:
    """Separate checked WGS84 axes and assign unique field names in column order."""
    data = layer.data
    lon, lat = data.pop(layer.lon_col), data.pop(layer.lat_col)
    # GeoPandas owns geometry. The GeoPackage driver owns geom and fid.
    used = {"geometry", "geom", "fid"}
    original = {str(key).casefold() for key in data.columns}
    attributes = {}
    for key, column in data.items():
        field = str(key)
        if field.casefold() == "geometry":
            column = column.map(_json_property)
        if field.casefold() in used:
            field = "property_" + field
            while field.casefold() in used or field.casefold() in original:
                field = "property_" + field
        attributes[field] = column
        used.add(field.casefold())
    return lon, lat, attributes


def _inline_geojson(layer: FeatureLayer) -> str:
    """Encode checked WGS84 points with the same attribute names as the GeoPackage."""
    lon, lat, attributes = _project_data(layer)
    features = [
        GeoJSONHandler.create_point_feature(
            float(x), float(y), {key: _json_property(value) for key, value in zip(attributes, row)}
        )
        for x, y, *row in zip(lon, lat, *attributes.values())
    ]
    return json.dumps(GeoJSONHandler.create_feature_collection(features), allow_nan=False)


# ---------------------------------------------------------------------------
# Constants
# ---------------------------------------------------------------------------

_QGIS_VERSION = "3.34.0-Prizren"
_WGS84_PROJ4 = "+proj=longlat +datum=WGS84 +no_defs"
_WGS84_WKT = (
    'GEOGCRS["WGS 84",ENSEMBLE["World Geodetic System 1984 ensemble",'
    'MEMBER["World Geodetic System 1984 (Transit)"],'
    'ELLIPSOID["WGS 84",6378137,298.257223563,LENGTHUNIT["metre",1]],'
    'ENSEMBLEACCURACY[2.0]],PRIMEM["Greenwich",0,ANGLEUNIT["degree",0.0174532925199433]],'
    'CS[ellipsoidal,2],AXIS["geodetic latitude (Lat)",north,ORDER[1],'
    'ANGLEUNIT["degree",0.0174532925199433]],'
    'AXIS["geodetic longitude (Lon)",east,ORDER[2],'
    'ANGLEUNIT["degree",0.0174532925199433]],USAGE[SCOPE["Horizontal component of 3D system."],'
    'AREA["World."],BBOX[-90,-180,90,180]],ID["EPSG",4326]]'
)


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------


def _indent(elem: ET.Element, level: int = 0) -> None:
    """Add pretty-print indentation to an ElementTree in-place."""
    indent_str = "\n" + "  " * level
    if len(elem):
        if not elem.text or not elem.text.strip():
            elem.text = indent_str + "  "
        if not elem.tail or not elem.tail.strip():
            elem.tail = indent_str
        for child in elem:
            _indent(child, level + 1)
        if not child.tail or not child.tail.strip():  # type: ignore[reportPossiblyUnbound]
            child.tail = indent_str  # type: ignore[reportPossiblyUnbound]
    else:
        if level and (not elem.tail or not elem.tail.strip()):
            elem.tail = indent_str


def _to_xml_string(root: ET.Element) -> str:
    """Serialise *root* to an indented XML string with declaration."""
    _indent(root)
    tree = ET.ElementTree(root)
    import io
    buf = io.BytesIO()
    tree.write(buf, encoding="UTF-8", xml_declaration=True)
    return buf.getvalue().decode("utf-8")


def _build_extent_from_layer(layer: FeatureLayer) -> dict[str, float]:
    """Require finite WGS84 points and return buffered bounds, or the world if empty."""
    if not layer:
        return {"xmin": -180, "ymin": -90, "xmax": 180, "ymax": 90}
    data = layer.data
    lon = finite_values(layer.lon_col, data[layer.lon_col])
    lat = finite_values(layer.lat_col, data[layer.lat_col])
    if (abs(lon) > 180).any():
        raise ValueError(f"{layer.lon_col} must be within [-180, 180] degrees")
    if (abs(lat) > 90).any():
        raise ValueError(f"{layer.lat_col} must be within [-90, 90] degrees")
    buffer = 0.1  # degrees
    return {
        "xmin": lon.min() - buffer,
        "ymin": lat.min() - buffer,
        "xmax": lon.max() + buffer,
        "ymax": lat.max() + buffer,
    }


def _sanitise_id(text: str) -> str:
    """Replace spaces and special characters with underscores."""
    return "".join(c if c.isalnum() or c in "-_." else "_" for c in str(text))


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------


class QGISExporter:
    """Generate QGIS project files and QML style definitions for well data."""

    # ------------------------------------------------------------------
    # QGS project generation
    # ------------------------------------------------------------------

    @classmethod
    def generate_project(cls, layer: FeatureLayer, *, datasource: str | None = None) -> str:
        """Generate a QGIS project XML string for the given layer.

        The OGR data source defaults to inline GeoJSON for standalone XML.

        Parameters
        ----------
        layer:
            WGS84 points with finite longitude in [-180, 180] and latitude
            in [-90, 90] degrees. Inline attributes named ``geometry``, ``geom``,
            ``fid`` or repeating a field name get a ``property_`` prefix until
            unique. Names are compared without regard to case.
        datasource:
            Optional OGR source string in place of inline GeoJSON.

        Returns
        -------
        str
            A QGIS project XML string.
        """
        layer_id = _sanitise_id(layer.name) + "_" + uuid.uuid4().hex[:8]
        extent = _build_extent_from_layer(layer)

        root = ET.Element("qgis", attrib={"version": _QGIS_VERSION})

        # ---- Title ----
        ET.SubElement(root, "title").text = layer.name

        # ---- CRS ----
        proj_crs = ET.SubElement(root, "projectCrs")
        crs_el = ET.SubElement(proj_crs, "spatialrefsys")
        ET.SubElement(crs_el, "authid").text = "EPSG:4326"
        ET.SubElement(crs_el, "proj4").text = _WGS84_PROJ4
        ET.SubElement(crs_el, "srsid").text = "3452"
        ET.SubElement(crs_el, "srid").text = "4326"
        ET.SubElement(crs_el, "description").text = "WGS 84"
        # QGIS ignores projectCrs when the project has projections disabled.
        settings = ET.SubElement(ET.SubElement(root, "properties"), "SpatialRefSys")
        ET.SubElement(settings, "ProjectionsEnabled", type="int").text = "1"

        # ---- Extent ----
        extent_el = ET.SubElement(root, "mapcanvas")
        ET.SubElement(extent_el, "xmin").text = str(extent["xmin"])
        ET.SubElement(extent_el, "ymin").text = str(extent["ymin"])
        ET.SubElement(extent_el, "xmax").text = str(extent["xmax"])
        ET.SubElement(extent_el, "ymax").text = str(extent["ymax"])

        # ---- Layer list ----
        projectlayers = ET.SubElement(root, "projectlayers")
        maplayer = ET.SubElement(
            projectlayers,
            "maplayer",
            attrib={"type": "vector", "geometry": "Point"},
        )
        ET.SubElement(maplayer, "id").text = layer_id
        ET.SubElement(maplayer, "layername").text = layer.name
        ET.SubElement(maplayer, "srs").append(crs_el)
        if datasource is None:
            # A pipe separates OGR provider options in QGIS.
            datasource = _inline_geojson(layer).replace("|", "\\u007c")
        ET.SubElement(maplayer, "datasource").text = datasource
        ET.SubElement(maplayer, "provider", encoding="UTF-8").text = "ogr"

        return _to_xml_string(root)

    @classmethod
    def write_project(
        cls,
        layer: FeatureLayer,
        filepath: str | Path,
    ) -> Path:
        """Write a ``.qgs`` project and a companion GeoPackage in the same folder.

        Parameters
        ----------
        layer:
            WGS84 points with finite longitude in [-180, 180] and latitude
            in [-90, 90] degrees. Empty layers retain their attribute columns.
            Reserved and repeated attribute names are prefixed as in
            ``generate_project``. A failed write preserves the previous project
            and removes the new GeoPackage and temporary XML.
        filepath:
            Destination file path (should end in ``.qgs``).

        Returns
        -------
        Path
            Resolved path to the written file.
        """
        filepath = Path(filepath)
        filepath.parent.mkdir(parents=True, exist_ok=True)
        import geopandas as gpd

        # A unique sibling keeps an earlier project's data intact on failure.
        package = filepath.with_name(f"wells-{uuid.uuid4().hex}.gpkg")
        temporary = package.with_suffix(".qgs.tmp")
        source = f"./{package.name}|layername=wells"
        project = cls.generate_project(layer, datasource=source)
        # Build points only from the checked axes. GeoPandas.from_features
        # would let a property named geometry replace the point.
        lon, lat, attributes = _project_data(layer)
        points = gpd.points_from_xy(lon, lat)
        frame = gpd.GeoDataFrame(attributes, geometry=points, crs="EPSG:4326")
        try:
            frame.to_file(package, driver="GPKG", layer="wells", index=False, geometry_type="Point")
            temporary.write_text(project, encoding="utf-8")
            temporary.replace(filepath)
        except Exception:
            package.unlink(missing_ok=True)
            raise
        finally:
            temporary.unlink(missing_ok=True)
        return filepath.resolve()

    # ------------------------------------------------------------------
    # QML style definition
    # ------------------------------------------------------------------

    @classmethod
    def generate_well_qml(cls, layer: FeatureLayer) -> str:
        """Generate a QML style definition string for well markers.

        The style uses an SVG circle marker scaled by water depth where
        the column is available, falling back to a simple circle.

        Parameters
        ----------
        layer:
            Source feature layer.

        Returns
        -------
        str
            A QGIS layer style XML string.
        """
        root = ET.Element("qgis", attrib={"version": _QGIS_VERSION})
        renderer = ET.SubElement(
            root,
            "renderer-v2",
            attrib={"type": "singleSymbol", "forceraster": "0"},
        )
        symbols_el = ET.SubElement(renderer, "symbols")
        symbol_el = ET.SubElement(
            symbols_el,
            "symbol",
            attrib={"name": "0", "type": "marker", "alpha": "1"},
        )
        data_defined_props = ET.SubElement(symbol_el, "data_defined_properties")
        ET.SubElement(data_defined_props, "Option", attrib={"type": "Map"})

        layer_el = ET.SubElement(
            symbol_el,
            "layer",
            attrib={"class": "SimpleMarker", "pass": "0", "enabled": "1"},
        )
        # Marker properties
        for prop_name, prop_val in [
            ("size", "4"),
            ("color", "0,0,255,255"),
            ("outline_color", "0,0,0,255"),
            ("outline_width", "0.4"),
            ("name", "circle"),
        ]:
            ET.SubElement(
                layer_el,
                "Option",
                attrib={"name": prop_name, "value": prop_val, "type": "QString"},
            )

        return _to_xml_string(root)

    @classmethod
    def write_well_qml(
        cls,
        layer: FeatureLayer,
        filepath: str | Path,
    ) -> Path:
        """Write the QML style definition to a ``.qml`` file.

        Parameters
        ----------
        layer:
            Source feature layer.
        filepath:
            Destination file path (should end in ``.qml``).

        Returns
        -------
        Path
            Resolved path to the written file.
        """
        filepath = Path(filepath)
        filepath.parent.mkdir(parents=True, exist_ok=True)
        filepath.write_text(cls.generate_well_qml(layer), encoding="utf-8")
        return filepath.resolve()

    # ------------------------------------------------------------------
    # GeoJSON helper
    # ------------------------------------------------------------------

    @classmethod
    def to_geojson_layer(cls, layer: FeatureLayer) -> dict:
        """Export the layer as a GeoJSON FeatureCollection dict.

        Parameters
        ----------
        layer:
            Source feature layer.

        Returns
        -------
        dict
            A GeoJSON FeatureCollection.
        """
        return layer.to_geojson()
