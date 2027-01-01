"""Offline, digest-bound GEBCO_2025 ESRI ASCII subsets.

Only geographic, corner-registered grids are admitted. Elevations are metres,
positive up; rows run north to south. This loader does not qualify survey data
or establish fitness for navigation, safety at sea or a route calculation.
"""

from dataclasses import dataclass
import hashlib
import json
from math import isfinite
from pathlib import Path

import numpy as np

MAX_FILE_BYTES = 8 * 1024 * 1024
MAX_CELLS = 250_000
_GRID_STEP = 1 / 240  # GEBCO_2025: 15 arc-seconds.
# Absolute degrees for spacing and origin; covers rounding over 43200 rows.
_GRID_TOLERANCE = 2e-8
_FIELDS = {"ncols", "nrows", "xllcorner", "yllcorner", "cellsize", "nodata_value"}


@dataclass(frozen=True)
class GEBCOSubset:
    """Cell-centre axes in degrees and north-first elevation/mask arrays."""

    longitude: np.ndarray
    latitude: np.ndarray
    elevation_m: np.ndarray
    valid_mask: np.ndarray
    provenance: dict

    @property
    def depth_m(self) -> np.ndarray:
        """Negative elevation clipped at zero, with missing cells preserved as NaN.

        Interpreting this as water depth assumes submerged terrain and a
        suitable vertical datum. Dry land below sea level also gives positive values.
        """
        return np.where(self.valid_mask, np.maximum(-self.elevation_m, 0), np.nan)


def _read_bounded(path: str | Path) -> bytes:
    try:
        with Path(path).open("rb") as stream:
            data = stream.read(MAX_FILE_BYTES + 1)
    except OSError as error:
        raise ValueError("Cannot read GEBCO input") from error
    if not data or len(data) > MAX_FILE_BYTES:
        raise ValueError("GEBCO input size must be between 1 byte and 8 MiB")
    return data


def _load_provenance(raw: bytes, provenance_path: str | Path) -> dict:
    provenance_bytes = _read_bounded(provenance_path)
    try:
        provenance = json.loads(provenance_bytes)
    except (ValueError, RecursionError) as error:
        raise ValueError("Malformed GEBCO provenance JSON") from error
    if not isinstance(provenance, dict) or provenance.get("edition") != "GEBCO_2025":
        raise ValueError("GEBCO provenance edition must be GEBCO_2025")
    if provenance.get("units") != {"elevation": "metres", "positive": "up", "coordinates": "degrees"}:
        raise ValueError("GEBCO provenance units must be metres, positive up, and degrees")
    for field in ("source_url", "doi", "attribution"):
        value = provenance.get(field)
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"GEBCO provenance {field} must be a nonempty string")
    if (provenance.get("subset_sha256") != hashlib.sha256(raw).hexdigest()
            or provenance.get("subset_byte_count") != len(raw)):
        raise ValueError("GEBCO subset digest or byte count mismatch")

    return provenance


def _parse_header(lines: list[str]) -> dict:
    header = {}
    for line in lines[:6]:
        parts = line.split()
        if len(parts) != 2:
            raise ValueError("Malformed ESRI ASCII header")
        key, value = parts[0].lower(), parts[1]
        if key not in _FIELDS or key in header:
            raise ValueError("Only unique corner-registered ESRI ASCII header fields are supported")
        try:
            header[key] = int(value) if key in {"ncols", "nrows"} else float(value)
        except ValueError as error:
            raise ValueError("Invalid ESRI ASCII header value") from error
    if set(header) != _FIELDS or not all(
        isfinite(header[k]) for k in _FIELDS - {"ncols", "nrows"}
    ):
        raise ValueError("Missing or nonfinite ESRI ASCII header fields")
    ncols, nrows = header["ncols"], header["nrows"]
    if ncols <= 0 or nrows <= 0:
        raise ValueError("GEBCO dimensions must be positive integers")
    if ncols * nrows > MAX_CELLS:
        raise ValueError("GEBCO subset exceeds 250000 cells")
    return header


def _validate_geometry(header: dict) -> None:
    ncols, nrows = header["ncols"], header["nrows"]
    step = header["cellsize"]
    xll, yll = header["xllcorner"], header["yllcorner"]
    # The source's rounded cellsize gives a 7.2e-9 degree polar edge excess.
    if (step <= 0 or not -180 <= xll < 180 or not -90 <= yll < 90
            or xll + ncols * step > 180 + 1e-7
            or yll + nrows * step > 90 + 1e-7):
        raise ValueError("Invalid or wrapped geographic extent")
    if abs(step - _GRID_STEP) > _GRID_TOLERANCE:
        raise ValueError("GEBCO_2025 cellsize must be 1/240 degree within 2e-8 degrees")
    for corner, base in ((xll, -180), (yll, -90)):
        nearest = base + round((corner - base) / _GRID_STEP) * _GRID_STEP
        if abs(corner - nearest) > _GRID_TOLERANCE:
            raise ValueError("GEBCO_2025 origin must lie on the 1/240 lattice within 2e-8 degrees")


def load_gebco_2025_subset(path: str | Path, provenance_path: str | Path) -> GEBCOSubset:
    """Validate local subset bytes and provenance, then return coordinates/data.

    Both files are bounded to 8 MiB and the grid to 250,000 cells before a cell
    array is allocated. Provenance must declare edition GEBCO_2025, the exact
    subset SHA-256/byte count, numeric subset_header, metre/positive-up/degree
    units and nonempty source_url/doi/attribution. Grid spacing and origins must
    match the 1/240-degree lattice within 2e-8 degrees (absolute). A caller-supplied
    provenance record does not authenticate a source.
    Malformed input raises ValueError. No network or solver is used.
    """
    raw = _read_bounded(path)
    provenance = _load_provenance(raw, provenance_path)

    lines = raw.decode("ascii").splitlines()
    header = _parse_header(lines)
    _validate_geometry(header)
    if provenance.get("subset_header") != header:
        raise ValueError("GEBCO provenance subset header mismatch")
    ncols, nrows = header["ncols"], header["nrows"]
    rows = [line.split() for line in lines[6:] if line.strip()]
    if len(rows) != nrows or any(len(row) != ncols for row in rows):
        raise ValueError("GEBCO cell rows do not match the declared shape")
    elevation = np.array(rows, dtype=float)
    if not np.isfinite(elevation).all():
        raise ValueError("GEBCO elevation values must be finite or the declared NODATA sentinel")
    valid = elevation != header["nodata_value"]
    elevation[~valid] = np.nan
    xll, yll, step = header["xllcorner"], header["yllcorner"], header["cellsize"]
    longitude = xll + (np.arange(ncols) + 0.5) * step
    latitude = yll + (nrows - np.arange(nrows) - 0.5) * step
    return GEBCOSubset(longitude, latitude, elevation, valid, provenance)
