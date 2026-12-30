# ABOUTME: Onshore field-development tracer — YAML layout + terrain routing + screening + plot.
# ABOUTME: Issue #1508 (tracer slice of epic #1507). Terrain: synthetic, CSV grid or DEM file (3DEP).
"""
digitalmodel.field_development.onshore_layout
==============================================

Tracer slice (#1508) of the onshore field-development epic (#1507): ONE demo
onshore field taken end-to-end —

  1. **YAML config**  — terrain grid spec, wells, flowlines, host pad, fluid
     properties, plot/scene output paths. ALL constants live in the YAML
     (see ``data/onshore_demo_field.yml``); nothing is hardcoded here.
  2. **Terrain**      — a small deterministic elevation grid. Either a
     ``synthetic`` analytic surface sampled onto a grid, a ``csv_grid``
     bundled elevation table, or a ``dem_file`` (ESRI ASCII grid or GeoTIFF,
     e.g. from worldenergydata's ``fetch_dem``; #1531).
  3. **Layout model** — typed asset/flowline objects placed on the terrain
     surface; straight-line plan routing with the flowline length computed
     OVER the terrain (3D length, not plan length).
  4. **Screening**    — Darcy-Weisbach frictional pressure drop per flowline
     with the Swamee-Jain explicit friction factor (laminar: f = 64/Re),
     plus the hydrostatic elevation term. See
     :func:`darcy_weisbach_pressure_drop` for the citation.
  5. **2D plot**      — deterministic matplotlib figure (terrain contours +
     assets + flowlines) saved to the path given in the config.
  6. **Scene export** — a JSON scene file consumed by the Blender fly-through
     script (``scripts/field_development/onshore_flythrough_bpy.py``); JSON so
     Blender's bundled Python needs no third-party packages.
  7. **API**          — :func:`screen_layout` is the single entry point:
     ``screen_layout(config_path) -> dict`` (layout summary + screening
     results + artifact paths).

Scope honesty
-------------
Screening-grade only: straight-line routing (no obstacle avoidance, no
least-cost path), single-phase incompressible pressure drop (no multiphase
flow assurance), DEM georeferencing not read (the config gives the
extents). Each of those is a follow-on workstream of epic #1507, not this
tracer.

Usage
-----
>>> from digitalmodel.field_development import screen_layout
>>> result = screen_layout(
...     "src/digitalmodel/field_development/data/onshore_demo_field.yml",
...     output_dir="outputs/field_development",
... )  # doctest: +SKIP
>>> result["flowlines"][0]["screening"]["dp_total_kpa"]  # doctest: +SKIP
"""

from __future__ import annotations

import json
import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Optional

import matplotlib
import numpy as np
import yaml

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, finite_values, non_negative, positive

matplotlib.use("Agg")  # non-interactive backend for file output
import matplotlib.pyplot as plt  # noqa: E402

from digitalmodel.infrastructure.utils.pipe_friction import (  # noqa: E402
    LAMINAR_REYNOLDS_LIMIT as LAMINAR_REYNOLDS_LIMIT,
    swamee_jain_friction_factor,
)
from .schematics.renderer import render_figure  # noqa: E402

# --- physical constants ------------------------------------------------------
GRAVITY_M_PER_S2 = 9.80665
SECONDS_PER_DAY = 86_400.0

_REQUIRED_SECTIONS = ("field", "terrain", "host", "wells", "flowlines", "fluid", "plot")


# ---------------------------------------------------------------------------
# Terrain
# ---------------------------------------------------------------------------


@dataclass
class TerrainGrid:
    """A small DEM-like elevation grid over a rectangular domain.

    ``z_m`` has shape ``(ny, nx)``; ``z_m[j, i]`` is the elevation at
    ``(x_m[i], y_m[j])``. Elevation queries use bilinear interpolation, the
    standard treatment of a gridded DEM between posts.
    """

    x_m: np.ndarray
    y_m: np.ndarray
    z_m: np.ndarray
    source: str = "synthetic"

    def elevation_at(self, x: float, y: float) -> float:
        """Bilinear-interpolated elevation at plan position (x, y) [m]."""
        xg, yg = self.x_m, self.y_m
        if not (xg[0] <= x <= xg[-1] and yg[0] <= y <= yg[-1]):
            raise ValueError(
                f"point ({x}, {y}) lies outside the terrain domain "
                f"x=[{xg[0]}, {xg[-1]}], y=[{yg[0]}, {yg[-1]}]"
            )
        i = int(np.clip(np.searchsorted(xg, x) - 1, 0, len(xg) - 2))
        j = int(np.clip(np.searchsorted(yg, y) - 1, 0, len(yg) - 2))
        tx = (x - xg[i]) / (xg[i + 1] - xg[i])
        ty = (y - yg[j]) / (yg[j + 1] - yg[j])
        z = self.z_m
        return float(
            z[j, i] * (1 - tx) * (1 - ty)
            + z[j, i + 1] * tx * (1 - ty)
            + z[j + 1, i] * (1 - tx) * ty
            + z[j + 1, i + 1] * tx * ty
        )


def _build_synthetic_terrain(spec: dict[str, Any]) -> TerrainGrid:
    """Deterministic analytic surface sampled onto a grid (DEM stand-in).

    z(x, y) = base + amplitude * sin(2*pi*x / x_wavelength) * cos(2*pi*y / y_wavelength)
    """
    x = np.linspace(float(spec["x_min_m"]), float(spec["x_max_m"]), int(spec["nx"]))
    y = np.linspace(float(spec["y_min_m"]), float(spec["y_max_m"]), int(spec["ny"]))
    xx, yy = np.meshgrid(x, y)
    z = float(spec["base_elevation_m"]) + float(spec["amplitude_m"]) * np.sin(
        2.0 * math.pi * xx / float(spec["x_wavelength_m"])
    ) * np.cos(2.0 * math.pi * yy / float(spec["y_wavelength_m"]))
    return TerrainGrid(x_m=x, y_m=y, z_m=z, source="synthetic")


def _build_csv_terrain(spec: dict[str, Any], base_dir: Path) -> TerrainGrid:
    """Elevation grid from a bundled CSV table of z values (row = one y line)."""
    csv_path = Path(spec["csv_path"])
    if not csv_path.is_absolute():
        csv_path = base_dir / csv_path
    z = np.loadtxt(csv_path, delimiter=",", ndmin=2)
    ny, nx = z.shape
    x = np.linspace(float(spec["x_min_m"]), float(spec["x_max_m"]), nx)
    y = np.linspace(float(spec["y_min_m"]), float(spec["y_max_m"]), ny)
    return TerrainGrid(x_m=x, y_m=y, z_m=z, source=f"csv_grid:{csv_path.name}")


_ASC_HEADER_KEYS = ("ncols", "nrows", "xllcorner", "xllcenter", "yllcorner",
                    "yllcenter", "cellsize", "nodata_value")
_GDAL_NODATA_TAG = 42113  # GeoTIFF ASCII tag written by GDAL and Esri services
_ASC_DEFAULT_NODATA = -9999.0  # Esri ASCII raster format: NODATA_value optional, default -9999


def _read_esri_ascii_grid(path: Path) -> tuple[np.ndarray, np.ndarray, float]:
    """Return (rows as stored, NODATA mask, NODATA_value) from an ESRI ASCII grid (.asc).

    Esri's format: ``NODATA_value`` is optional, default -9999.
    """
    tokens = path.read_text(encoding="utf-8").split()
    header: dict[str, str] = {}
    while len(tokens) >= 2 and tokens[0].lower() in _ASC_HEADER_KEYS:
        header[tokens[0].lower()] = tokens[1]
        tokens = tokens[2:]
    for key in ("ncols", "nrows"):
        if key not in header or not header[key].isdigit():
            raise ValueError(f"{path.name}: header needs a whole-number {key}")
    ncols, nrows = int(header["ncols"]), int(header["nrows"])
    if len(tokens) != ncols * nrows:
        raise ValueError(f"{path.name}: expected {ncols * nrows} cells, got {len(tokens)}")
    try:
        cells = np.array([float(t) for t in tokens]).reshape(nrows, ncols)
        nodata = float(header.get("nodata_value", _ASC_DEFAULT_NODATA))
    except ValueError as exc:
        raise ValueError(f"{path.name}: malformed value ({exc})") from exc
    return cells, cells == nodata, nodata


def _read_tiff_band(path: Path) -> tuple[np.ndarray, Optional[np.ndarray], Optional[float]]:
    """Return (rows as stored, NODATA mask, GDAL_NODATA) from a single-band (Geo)TIFF.

    Compare NODATA in the band's own type before widening. Float32 bands
    use GDAL's relative tolerance after rounding the tag to Float32.
    A bilevel (mode "1") or palette (mode "P") band is refused: it holds
    booleans or colour indices, not elevations.
    """
    from PIL import Image
    from PIL.TiffImagePlugin import BITSPERSAMPLE, SAMPLEFORMAT

    with Image.open(path) as img:
        if len(img.getbands()) != 1:
            raise ValueError(f"{path.name}: expected one band, got {img.getbands()}")
        if img.mode in ("1", "P"):
            raise ValueError(f"{path.name}: band mode {img.mode!r} holds no elevations")
        tags = getattr(img, "tag_v2", {})
        raw = np.asarray(img)
        # Pillow decodes UInt32 as signed mode I. TIFF SampleFormat defaults
        # to unsigned (1), including when the tag is absent.
        if (
            img.mode == "I"
            and tags.get(BITSPERSAMPLE) == (32,)
            and tags.get(SAMPLEFORMAT, (1,)) == (1,)
        ):
            raw = raw.view(np.uint32)
        tag = tags.get(_GDAL_NODATA_TAG)
    try:
        nodata = float(str(tag).strip("\x00 ")) if tag is not None else None
    except ValueError as exc:
        raise ValueError(f"{path.name}: malformed GDAL_NODATA {tag!r}") from exc
    if nodata is None:
        hit = None
    elif raw.dtype.kind == "f":
        # GDAL 3.10 gdal_priv.h, ARE_REAL_EQUAL with the default two ULPs.
        with np.errstate(over="ignore", invalid="ignore"):
            sentinel = raw.dtype.type(nodata)
            tolerance = np.finfo(np.float32).eps * np.abs(raw + sentinel) * 2
            hit = (raw == sentinel) | (np.abs(raw - sentinel) < tolerance)
    else:
        hit = raw == nodata  # an integer band: exact in float64
    return raw.astype(float), hit, nodata


_DEM_READERS = {".asc": _read_esri_ascii_grid, ".tif": _read_tiff_band, ".tiff": _read_tiff_band}


def _build_dem_file_terrain(spec: dict[str, Any], base_dir: Path) -> TerrainGrid:
    """Elevation grid from a real DEM file: ESRI ASCII grid or single-band GeoTIFF.

    The consumer path for worldenergydata's ``fetch_dem`` GeoTIFF (#1531).
    The file supplies the elevation posts only; ``x_min_m`` .. ``y_max_m``
    give the first and last post positions in the layout's local metres
    (the file's georeferencing is not read). Rows are taken north-up, as DEM
    files store them: the first stored row is ``y_max_m``. Accepted: a
    ``.asc``/``.tif``/``.tiff`` path, at least 2 x 2 posts, every post finite
    and not NODATA (.asc: the header value, default -9999; .tif: GDAL_NODATA,
    matched in the band's own type), finite real extents with max above min.
    Refused: any other path type, booleans, NaN/inf posts or extents, None,
    complex, time values, masked extents, malformed text, bilevel or palette
    TIFF bands. Float64 TIFFs cannot be opened by Pillow and are refused.
    """
    if not isinstance(spec.get("path"), (str, Path)):
        raise ValueError(f"terrain.path must be a file path, got {spec.get('path')!r}")
    path = Path(spec["path"])
    if not path.is_absolute():
        path = base_dir / path
    reader = _DEM_READERS.get(path.suffix.lower())
    if reader is None:
        raise ValueError(f"terrain.path suffix must be one of {sorted(_DEM_READERS)}, got {path.name}")
    cells, hit, nodata = reader(path)
    if hit is not None and np.any(hit):
        count = int(np.sum(hit))
        raise ValueError(f"{path.name}: {count} cell(s) hold NODATA_value {nodata}; fill or clip them")
    z = finite_values(f"terrain {path.name} elevations", np.flipud(cells))
    ny, nx = z.shape
    if nx < 2 or ny < 2:
        raise ValueError(f"{path.name}: need at least 2 x 2 posts, got {nx} x {ny}")
    ext = {k: finite(f"terrain.{k}", spec.get(k)) for k in ("x_min_m", "x_max_m", "y_min_m", "y_max_m")}
    for lo, hi in (("x_min_m", "x_max_m"), ("y_min_m", "y_max_m")):
        if not ext[hi] > ext[lo]:
            raise ValueError(f"terrain.{hi} must exceed terrain.{lo}, got {ext[hi]} <= {ext[lo]}")
    x = np.linspace(ext["x_min_m"], ext["x_max_m"], nx)
    y = np.linspace(ext["y_min_m"], ext["y_max_m"], ny)
    return TerrainGrid(x_m=x, y_m=y, z_m=z, source=f"dem_file:{path.name}")


def build_terrain(spec: dict[str, Any], base_dir: Path) -> TerrainGrid:
    """Build the terrain grid described by the config ``terrain`` section."""
    kind = spec.get("kind")
    if kind == "synthetic":
        return _build_synthetic_terrain(spec)
    if kind == "csv_grid":
        return _build_csv_terrain(spec, base_dir)
    if kind == "dem_file":
        return _build_dem_file_terrain(spec, base_dir)
    raise ValueError(
        f"terrain.kind must be 'synthetic', 'csv_grid' or 'dem_file', got {kind!r}"
    )


# ---------------------------------------------------------------------------
# Layout model
# ---------------------------------------------------------------------------


@dataclass
class Asset:
    """A surface asset placed on the terrain (well pad or host/processing pad)."""

    asset_id: str
    name: str
    kind: str  # "well" | "host"
    x_m: float
    y_m: float
    z_m: float
    rate_m3_per_day: float = 0.0


@dataclass
class FlowlineRoute:
    """A routed flowline: straight in plan, draped over the terrain surface."""

    flowline_id: str
    from_id: str
    to_id: str
    inner_diameter_m: float
    roughness_m: float
    rate_m3_per_day: float
    path_xyz_m: np.ndarray = field(repr=False)  # (n, 3) sampled polyline
    plan_length_m: float = 0.0
    terrain_length_m: float = 0.0
    elevation_change_m: float = 0.0  # z_to - z_from


@dataclass
class FieldLayout:
    """Typed layout of one onshore field on its terrain."""

    name: str
    terrain: TerrainGrid
    host: Asset
    wells: list[Asset]
    flowlines: list[FlowlineRoute]


def load_field_config(config_path: str | Path) -> dict[str, Any]:
    """Load and validate the onshore field YAML config."""
    path = Path(config_path)
    with open(path, "r", encoding="utf-8") as fh:
        config = yaml.safe_load(fh)
    if not isinstance(config, dict):
        raise ValueError(f"config {path} did not parse to a mapping")
    missing = [key for key in _REQUIRED_SECTIONS if key not in config]
    if missing:
        raise ValueError(f"config {path} missing required sections: {missing}")
    if not config["wells"]:
        raise ValueError("config must define at least one well")
    if not config["flowlines"]:
        raise ValueError("config must define at least one flowline")
    return config


def _drape_leg(
    surface: TerrainGrid,
    p0: tuple[float, float],
    p1: tuple[float, float],
    sample_spacing_m: float,
    *, include_crossings: bool = True,
) -> np.ndarray:
    """One straight plan leg p0 -> p1, sampled and draped over the surface.

    Returns an (n+1, 3) array including both endpoints; z is the bilinear
    surface elevation at each sample.
    """
    plan_length = math.hypot(p1[0] - p0[0], p1[1] - p0[1])
    n_segments = max(1, int(math.ceil(plan_length / sample_spacing_m)))
    t = np.linspace(0.0, 1.0, n_segments + 1)
    if include_crossings:
        # A regular sample can skip alternating peaks and troughs of the DEM.
        for posts, start, end in ((surface.x_m, p0[0], p1[0]), (surface.y_m, p0[1], p1[1])):
            if start != end:
                crossings = (posts - start) / (end - start)
                t = np.union1d(t, crossings[(crossings > 0) & (crossings < 1)])
    xs = p0[0] + t * (p1[0] - p0[0])
    ys = p0[1] + t * (p1[1] - p0[1])
    zs = np.array([surface.elevation_at(x, y) for x, y in zip(xs, ys)])
    return np.column_stack([xs, ys, zs])


def _route_flowline(
    spec: dict[str, Any],
    assets: dict[str, Asset],
    terrain: TerrainGrid,
    sample_spacing_m: float,
) -> FlowlineRoute:
    """Straight-line plan route, sampled and draped over the terrain."""
    from_id, to_id = str(spec["from_well"]), str(spec["to"])
    for asset_id in (from_id, to_id):
        if asset_id not in assets:
            raise ValueError(
                f"flowline {spec.get('id')!r} references unknown asset {asset_id!r}"
            )
    a, b = assets[from_id], assets[to_id]
    if a.kind != "well" or b.kind != "host":
        raise ValueError("Onshore flowlines must route directly from a well to the host")
    plan_length = math.hypot(b.x_m - a.x_m, b.y_m - a.y_m)
    path = _drape_leg(terrain, (a.x_m, a.y_m), (b.x_m, b.y_m), sample_spacing_m)
    seg = np.diff(path, axis=0)
    terrain_length = float(np.sum(np.sqrt(np.sum(seg**2, axis=1))))
    return FlowlineRoute(
        flowline_id=str(spec["id"]),
        from_id=from_id,
        to_id=to_id,
        inner_diameter_m=positive("inner_diameter_m", spec["inner_diameter_m"]),
        roughness_m=non_negative("roughness_m", spec["roughness_m"]),
        rate_m3_per_day=a.rate_m3_per_day,
        path_xyz_m=path,
        plan_length_m=plan_length,
        terrain_length_m=terrain_length,
        elevation_change_m=float(path[-1, 2] - path[0, 2]),
    )


def build_layout(config: dict[str, Any], base_dir: str | Path = ".") -> FieldLayout:
    """Build the typed field layout from a validated config mapping.

    ``base_dir`` resolves relative data paths inside the config (e.g. a
    ``csv_grid`` terrain file) — pass the config file's parent directory.
    """
    base = Path(base_dir)
    terrain = build_terrain(config["terrain"], base)

    host_spec = config["host"]
    host = Asset(
        asset_id=str(host_spec["id"]),
        name=str(host_spec.get("name", host_spec["id"])),
        kind="host",
        x_m=float(host_spec["x_m"]),
        y_m=float(host_spec["y_m"]),
        z_m=terrain.elevation_at(float(host_spec["x_m"]), float(host_spec["y_m"])),
    )
    wells = [
        Asset(
            asset_id=str(w["id"]),
            name=str(w.get("name", w["id"])),
            kind="well",
            x_m=float(w["x_m"]),
            y_m=float(w["y_m"]),
            z_m=terrain.elevation_at(float(w["x_m"]), float(w["y_m"])),
            rate_m3_per_day=positive("rate_m3_per_day", w["rate_m3_per_day"]),
        )
        for w in config["wells"]
    ]
    assets = {host.asset_id: host, **{w.asset_id: w for w in wells}}
    if len(assets) != 1 + len(wells):
        raise ValueError("asset ids must be unique across host and wells")

    routing = config.get("routing", {})
    sample_spacing = positive("sample_spacing_m", routing.get("sample_spacing_m", 25.0))
    flowlines = [
        _route_flowline(fl, assets, terrain, sample_spacing)
        for fl in config["flowlines"]
    ]
    return FieldLayout(
        name=str(config["field"]["name"]),
        terrain=terrain,
        host=host,
        wells=wells,
        flowlines=flowlines,
    )


# ---------------------------------------------------------------------------
# Screening calc — Darcy-Weisbach + Swamee-Jain
# ---------------------------------------------------------------------------


def darcy_weisbach_pressure_drop(
    rate_m3_per_s: float,
    length_m: float,
    inner_diameter_m: float,
    roughness_m: float,
    density_kg_per_m3: float,
    viscosity_pa_s: float,
    elevation_change_m: float = 0.0,
) -> dict[str, float]:
    """Single-phase incompressible flowline pressure drop (screening grade).

    Frictional term: Darcy-Weisbach, dp = f (L/D) (rho v^2 / 2), with the
    friction factor from :func:`swamee_jain_friction_factor` (citation there).
    Elevation term: hydrostatic, dp = rho g dz (positive uphill).

    Reference for Darcy-Weisbach: e.g. White, F.M., "Fluid Mechanics",
    McGraw-Hill, ch. 6 (viscous flow in ducts).

    Inputs are SI. Non-finite values, non-positive density or viscosity,
    negative roughness and relative roughness above the Swamee-Jain fit range
    (1e-2, see the helper) raise ValueError. The range check catches roughness
    entered in millimetres instead of metres for common bore sizes.
    """
    values = {
        "rate_m3_per_s": rate_m3_per_s,
        "length_m": length_m,
        "inner_diameter_m": inner_diameter_m,
        "roughness_m": roughness_m,
        "density_kg_per_m3": density_kg_per_m3,
        "viscosity_pa_s": viscosity_pa_s,
        "elevation_change_m": elevation_change_m,
    }
    for name, value in values.items():
        finite(name, value)
    if inner_diameter_m <= 0 or length_m < 0:
        raise ValueError("inner_diameter_m must be > 0 and length_m >= 0")
    if rate_m3_per_s <= 0:
        raise ValueError(f"rate_m3_per_s must be > 0, got {rate_m3_per_s!r}")
    if density_kg_per_m3 <= 0 or viscosity_pa_s <= 0:
        raise ValueError("density_kg_per_m3 and viscosity_pa_s must be > 0")
    if roughness_m < 0:
        raise ValueError(f"roughness_m must be >= 0, got {roughness_m!r}")
    if roughness_m / inner_diameter_m > 1e-2:
        raise ValueError(
            "relative roughness exceeds the Swamee-Jain fit range 1e-2; "
            "check that roughness_m is in metres"
        )
    area = math.pi * inner_diameter_m**2 / 4.0
    velocity = rate_m3_per_s / area
    reynolds = density_kg_per_m3 * velocity * inner_diameter_m / viscosity_pa_s
    friction = swamee_jain_friction_factor(reynolds, roughness_m / inner_diameter_m)
    dp_friction = (
        friction * (length_m / inner_diameter_m) * density_kg_per_m3 * velocity**2 / 2.0
    )
    dp_elevation = density_kg_per_m3 * GRAVITY_M_PER_S2 * elevation_change_m
    return {
        "velocity_m_per_s": velocity,
        "reynolds": reynolds,
        "friction_factor": friction,
        "flow_regime": "laminar" if reynolds < LAMINAR_REYNOLDS_LIMIT else "turbulent",
        "dp_friction_kpa": dp_friction / 1_000.0,
        "dp_elevation_kpa": dp_elevation / 1_000.0,
        "dp_total_kpa": (dp_friction + dp_elevation) / 1_000.0,
    }


def screen_flowline(
    flowline: FlowlineRoute,
    fluid: dict[str, Any],
    screening: Optional[dict[str, Any]] = None,
) -> dict[str, Any]:
    """Apply the pressure-drop screen to one routed flowline.

    Uses the TERRAIN length (3D) as the hydraulic length and the endpoint
    elevation difference for the hydrostatic term. Adds a pass/fail velocity
    flag against ``screening.max_velocity_m_per_s`` when configured.
    """
    result = darcy_weisbach_pressure_drop(
        rate_m3_per_s=flowline.rate_m3_per_day / SECONDS_PER_DAY,
        length_m=flowline.terrain_length_m,
        inner_diameter_m=flowline.inner_diameter_m,
        roughness_m=flowline.roughness_m,
        density_kg_per_m3=positive("density_kg_per_m3", fluid["density_kg_per_m3"]),
        viscosity_pa_s=positive("viscosity_pa_s", fluid["viscosity_pa_s"]),
        elevation_change_m=flowline.elevation_change_m,
    )
    max_velocity = (screening or {}).get("max_velocity_m_per_s")
    if max_velocity is not None:
        result["velocity_ok"] = within_limit(
            result["velocity_m_per_s"], positive("max_velocity_m_per_s", max_velocity)
        )
    return result


# ---------------------------------------------------------------------------
# 2D layout plot
# ---------------------------------------------------------------------------


def plot_layout(
    layout: FieldLayout,
    output_path: str | Path,
    output_format: str = "png",
    dpi: int = 150,
) -> str:
    """Deterministic 2D layout figure: terrain contours + assets + flowlines."""
    fig, ax = plt.subplots(figsize=(9, 8))
    terrain = layout.terrain
    filled = ax.contourf(
        terrain.x_m, terrain.y_m, terrain.z_m, levels=12, cmap="terrain", alpha=0.75
    )
    contours = ax.contour(
        terrain.x_m,
        terrain.y_m,
        terrain.z_m,
        levels=12,
        colors="dimgray",
        linewidths=0.5,
    )
    ax.clabel(contours, inline=True, fontsize=7, fmt="%.0f")
    fig.colorbar(filled, ax=ax, label="Elevation [m]")

    for fl in layout.flowlines:
        ax.plot(
            fl.path_xyz_m[:, 0],
            fl.path_xyz_m[:, 1],
            color="firebrick",
            linewidth=2.0,
            zorder=3,
        )
        mid = fl.path_xyz_m[len(fl.path_xyz_m) // 2]
        ax.annotate(
            f"{fl.flowline_id}: {fl.terrain_length_m:,.0f} m",
            (mid[0], mid[1]),
            textcoords="offset points",
            xytext=(6, 6),
            fontsize=8,
        )
    for well in layout.wells:
        ax.plot(well.x_m, well.y_m, "o", color="black", markersize=8, zorder=4)
        ax.annotate(
            well.asset_id,
            (well.x_m, well.y_m),
            textcoords="offset points",
            xytext=(8, -12),
            fontsize=9,
        )
    host = layout.host
    ax.plot(host.x_m, host.y_m, "s", color="navy", markersize=12, zorder=4)
    ax.annotate(
        host.asset_id,
        (host.x_m, host.y_m),
        textcoords="offset points",
        xytext=(10, 8),
        fontsize=10,
        weight="bold",
    )

    ax.set_xlabel("Easting [m]")
    ax.set_ylabel("Northing [m]")
    ax.set_title(f"{layout.name} — onshore layout (screening)")
    ax.set_aspect("equal")
    saved = render_figure(fig, str(output_path), output_format, dpi=dpi)
    plt.close(fig)
    return saved


# ---------------------------------------------------------------------------
# Scene export (Blender fly-through input)
# ---------------------------------------------------------------------------


def export_scene_json(layout: FieldLayout, output_path: str | Path) -> str:
    """Write the layout as a JSON scene for the bpy fly-through script.

    JSON (not YAML/pickle) so Blender's bundled Python can read it with the
    standard library only. Consumed by
    ``scripts/field_development/onshore_flythrough_bpy.py``.
    """
    scene = {
        "field_name": layout.name,
        "terrain": {
            "x_m": layout.terrain.x_m.tolist(),
            "y_m": layout.terrain.y_m.tolist(),
            "z_m": layout.terrain.z_m.tolist(),
            "source": layout.terrain.source,
        },
        "assets": [
            {
                "id": a.asset_id,
                "name": a.name,
                "kind": a.kind,
                "x_m": a.x_m,
                "y_m": a.y_m,
                "z_m": a.z_m,
            }
            for a in [layout.host, *layout.wells]
        ],
        "flowlines": [
            {
                "id": fl.flowline_id,
                "from": fl.from_id,
                "to": fl.to_id,
                "path_xyz_m": fl.path_xyz_m.tolist(),
            }
            for fl in layout.flowlines
        ],
    }
    dest = Path(output_path)
    dest.parent.mkdir(parents=True, exist_ok=True)
    with open(dest, "w", encoding="utf-8") as fh:
        json.dump(scene, fh)
    return str(dest)


# ---------------------------------------------------------------------------
# API entry point
# ---------------------------------------------------------------------------


def _resolve_output(configured: str, output_dir: Optional[str | Path]) -> Path:
    """Configured output path, optionally redirected into ``output_dir``."""
    path = Path(configured)
    if output_dir is not None:
        return Path(output_dir) / path.name
    return path


def screen_layout(
    config_path: str | Path, output_dir: Optional[str | Path] = None
) -> dict[str, Any]:
    """Run the onshore layout tracer end-to-end from a YAML config.

    Loads the config, builds terrain + layout, screens every flowline
    (Darcy-Weisbach + Swamee-Jain, see :func:`darcy_weisbach_pressure_drop`),
    renders the 2D layout plot, and exports the Blender scene JSON.

    Parameters
    ----------
    config_path : str | Path
        Field YAML (schema: ``data/onshore_demo_field.yml``).
    output_dir : str | Path, optional
        Redirect all output artifacts (plot, scene JSON) into this directory,
        keeping the configured file names. Default: use the config paths as-is
        (relative paths resolve against the current working directory).

    Returns
    -------
    dict
        Layout summary + per-flowline screening results + artifact paths.
    """
    config_file = Path(config_path)
    config = load_field_config(config_file)
    layout = build_layout(config, base_dir=config_file.parent)

    fluid = config["fluid"]
    screening_cfg = config.get("screening", {})
    flowline_rows = []
    for fl in layout.flowlines:
        flowline_rows.append(
            {
                "id": fl.flowline_id,
                "from": fl.from_id,
                "to": fl.to_id,
                "rate_m3_per_day": fl.rate_m3_per_day,
                "inner_diameter_m": fl.inner_diameter_m,
                "plan_length_m": round(fl.plan_length_m, 2),
                "terrain_length_m": round(fl.terrain_length_m, 2),
                "elevation_change_m": round(fl.elevation_change_m, 2),
                "screening": screen_flowline(fl, fluid, screening_cfg),
            }
        )

    plot_cfg = config["plot"]
    plot_path = plot_layout(
        layout,
        _resolve_output(plot_cfg["output_path"], output_dir),
        output_format=str(plot_cfg.get("format", "png")),
        dpi=int(plot_cfg.get("dpi", 150)),
    )
    scene_cfg = config.get("scene_export", {})
    scene_path: Optional[str] = None
    if scene_cfg.get("output_path"):
        scene_path = export_scene_json(
            layout, _resolve_output(scene_cfg["output_path"], output_dir)
        )

    terrain = layout.terrain
    return {
        "field": layout.name,
        "terrain": {
            "source": terrain.source,
            "x_range_m": [float(terrain.x_m[0]), float(terrain.x_m[-1])],
            "y_range_m": [float(terrain.y_m[0]), float(terrain.y_m[-1])],
            "z_range_m": [float(terrain.z_m.min()), float(terrain.z_m.max())],
        },
        "host": {"id": layout.host.asset_id, "z_m": round(layout.host.z_m, 2)},
        "wells": [
            {
                "id": w.asset_id,
                "x_m": w.x_m,
                "y_m": w.y_m,
                "z_m": round(w.z_m, 2),
                "rate_m3_per_day": w.rate_m3_per_day,
            }
            for w in layout.wells
        ],
        "flowlines": flowline_rows,
        "plot_path": plot_path,
        "scene_path": scene_path,
    }
