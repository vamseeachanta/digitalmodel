"""GeoJSON file handler for reading, writing, and converting GeoJSON data.

Uses standard json module to keep core dependencies minimal.
"""

from __future__ import annotations

import json
import logging
from pathlib import Path
from tempfile import NamedTemporaryFile

import pandas as pd

from digitalmodel.common.validate import finite_values, in_range
from digitalmodel.gis.io._properties import _features_with_properties

logger = logging.getLogger(__name__)


def _null_missing_properties(feature: dict) -> dict:
    """Replace missing scalar attributes without altering geometry or caller data."""
    if not isinstance(feature, dict) or not isinstance(feature.get("properties"), dict):
        return feature
    properties = {
        key: None if pd.api.types.is_scalar(value) and pd.isna(value) else value
        for key, value in feature["properties"].items()
    }
    return {**feature, "properties": properties}


class GeoJSONHandler:
    """Handles reading, writing, and conversion of GeoJSON data."""

    @staticmethod
    def read(file_path: str | Path) -> dict:
        """Read a GeoJSON file and return parsed dict.

        Args:
            file_path: Path to the GeoJSON file.

        Returns:
            Parsed GeoJSON dict (typically a FeatureCollection).

        Raises:
            FileNotFoundError: If the file does not exist.
            json.JSONDecodeError: If the file contains invalid JSON.
        """
        path = Path(file_path)
        if not path.exists():
            raise FileNotFoundError(f"GeoJSON file not found: {path}")

        with path.open("r", encoding="utf-8") as f:
            data = json.load(f)

        logger.info("Read GeoJSON file: %s", path)
        return data

    @staticmethod
    def write(data: dict, file_path: str | Path, indent: int = 2) -> Path:
        """Write a GeoJSON dict to file.

        Args:
            data: GeoJSON dict to write.
            file_path: Destination file path.
            indent: JSON indentation level.

        Returns:
            Path to the written file.
        """
        path = Path(file_path)
        path.parent.mkdir(parents=True, exist_ok=True)

        if data.get("type") == "FeatureCollection":
            data = {**data, "features": [_null_missing_properties(f) for f in data["features"]]}
        elif data.get("type") == "Feature":
            data = _null_missing_properties(data)

        stream = NamedTemporaryFile(mode="w", dir=path.parent, encoding="utf-8", delete=False)
        temporary = Path(stream.name)
        try:
            with stream:
                json.dump(data, stream, indent=indent, allow_nan=False)
            temporary.replace(path)
        finally:
            temporary.unlink(missing_ok=True)
        logger.info("Wrote GeoJSON file: %s", path)
        return path

    @staticmethod
    def features_to_dataframe(features: list[dict]) -> pd.DataFrame:
        """Convert GeoJSON features to a pandas DataFrame.

        Extracts geometry coordinates as latitude/longitude columns and
        flattens properties into columns. Handles Point geometries by
        extracting lon/lat directly, and Polygon geometries by computing
        the centroid.

        Point and polygon ordinates must be finite real numbers. Property
        names are strings and share one mapping across all rows. Values
        may be missing.

        Args:
            features: List of GeoJSON Feature dicts.

        Returns:
            DataFrame with longitude, latitude, and property columns.
        """
        rows = []
        for feature, properties in _features_with_properties(features, {"longitude", "latitude"}):
            geometry = feature.get("geometry") or {}
            geom_type = geometry.get("type", "")
            coordinates = geometry.get("coordinates")

            longitude = None
            latitude = None

            if geom_type == "Point":
                point = finite_values("point coordinates", coordinates)
                if point.ndim != 1 or point.size < 2:
                    raise ValueError("point requires longitude and latitude")
                longitude, latitude = point[:2]
            elif geom_type == "Polygon" and coordinates:
                coordinates = [finite_values("polygon ring", ring) for ring in coordinates]
                longitude, latitude = _polygon_centroid(coordinates)

            row = {
                "longitude": longitude,
                "latitude": latitude,
                **properties,
            }
            rows.append(row)

        return pd.DataFrame(rows)

    @staticmethod
    def dataframe_to_features(
        df: pd.DataFrame,
        lon_col: str = "longitude",
        lat_col: str = "latitude",
        properties_cols: list[str] | None = None,
    ) -> list[dict]:
        """Convert DataFrame rows to GeoJSON Feature dicts.

        Each row becomes a Point Feature with the specified longitude and
        latitude columns used for the geometry.

        Args:
            df: DataFrame with unique string column names and distinct axes.
                Missing scalar attributes are written as JSON null.
            lon_col: Finite real longitude in [-180, 180] degrees.
            lat_col: Finite real latitude in [-90, 90] degrees.
            properties_cols: Column names to include as feature properties.
                If None, all columns except lon_col and lat_col are included.

        Returns:
            List of GeoJSON Feature dicts.
        """
        # A records dictionary silently keeps only the last duplicate field.
        if not df.columns.is_unique:
            raise ValueError("GeoJSON cannot represent duplicate column names")
        if not all(isinstance(col, str) for col in df.columns):
            raise ValueError("GeoJSON column names must be strings")
        if lon_col == lat_col:
            raise ValueError("longitude and latitude must use distinct columns")
        if properties_cols is None:
            properties_cols = [
                col for col in df.columns if col not in (lon_col, lat_col)
            ]

        features = []
        for row in df.to_dict(orient="records"):
            properties = {col: row[col] for col in properties_cols}
            feature = GeoJSONHandler.create_point_feature(
                longitude=in_range(lon_col, row[lon_col], -180, 180),
                latitude=in_range(lat_col, row[lat_col], -90, 90),
                properties=properties,
            )
            features.append(feature)

        return features

    @staticmethod
    def create_feature_collection(features: list[dict]) -> dict:
        """Wrap a list of features in a GeoJSON FeatureCollection.

        Args:
            features: List of GeoJSON Feature dicts.

        Returns:
            GeoJSON FeatureCollection dict.
        """
        return {
            "type": "FeatureCollection",
            "features": features,
        }

    @staticmethod
    def create_point_feature(
        longitude: float,
        latitude: float,
        properties: dict | None = None,
    ) -> dict:
        """Create a single GeoJSON Point Feature.

        Args:
            longitude: The longitude coordinate.
            latitude: The latitude coordinate.
            properties: Optional dict of feature properties.

        Returns:
            GeoJSON Feature dict with Point geometry.
        """
        return {
            "type": "Feature",
            "geometry": {
                "type": "Point",
                "coordinates": [longitude, latitude],
            },
            "properties": properties or {},
        }


def _polygon_centroid(rings) -> tuple[float, float]:
    """Planar area centroid, subtracting each hole regardless of winding."""
    from shapely.geometry import Polygon

    polygon = Polygon(rings[0], rings[1:])
    if polygon.area <= 0:
        raise ValueError("polygon needs positive area for a centroid")
    centroid = polygon.centroid
    return centroid.x, centroid.y
