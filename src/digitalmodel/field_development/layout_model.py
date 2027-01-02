# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Full field-layout model — YAML asset schema + layout engine over terrain/bathymetry.
# ABOUTME: Issue #1509 (workstream B of epic #1507). Generalizes the #1508 onshore tracer.
"""
digitalmodel.field_development.layout_model
============================================

Workstream B (#1509) of the field-development epic (#1507): the FULL
field-layout model, generalizing the onshore tracer
(:mod:`digitalmodel.field_development.onshore_layout`, #1508) —

1. **Full asset schema (YAML-first)** — beyond the tracer's host/wells the
   schema covers the subsea/onshore taxonomy: ``host``, ``vessel``, ``well``,
   ``tree``, ``manifold`` assets connected by ``jumper``, ``flowline``,
   ``pipeline``, ``umbilical`` links. The renewables extension (#1513,
   workstream B3) adds ``wind_turbine`` / ``offshore_substation`` assets and
   electrical ``array_cable`` / ``export_cable`` connections (``voltage_kv``,
   optional ``conductor_size_mm2``), validated so cables only connect
   electrical-capable assets. ALL configuration is externalized to YAML (see
   ``data/offshore_demo_field.yml`` and ``data/offshore_wind_demo_field.yml``);
   nothing is hardcoded here.
2. **Offshore-ready surface** — the surface is the tracer's
   :class:`~digitalmodel.field_development.onshore_layout.TerrainGrid`
   (bilinear DEM queries). Elevation is signed relative to the field datum
   (sea level offshore), so bathymetry is simply NEGATIVE elevation — the
   later offshore data slice swaps the surface DATA, not this model.
3. **Layout engine** — assets are draped onto the surface (optional explicit
   ``z_m`` override for floating hosts/vessels at the waterline); connections
   route through optional intermediate plan waypoints as piecewise straight
   legs, each leg sampled and draped over the surface, with TRUE 3D lengths.
4. **Back-compat** — the tracer schema (``host``/``wells``/``flowlines`` with
   ``from_well``) still loads: :func:`load_layout_config` normalizes it into
   the generalized ``assets``/``connections`` form.

Scope honesty
-------------
Routing is piecewise straight in plan (no pathfinding, no obstacle avoidance,
no least-cost optimization — follow-on workstreams of #1507). A floating
host's riser defaults to the straight final segment from the last draped
sample up to its explicit ``z_m``. Opt-in ``riser_shape: catenary`` uses the
existing simplified solver; degenerate geometry retains the straight fallback.
Both shapes are screening-grade geometry, not a designed riser analysis.
Hydraulic screening lives in workstream D and in the tracer's
:func:`~digitalmodel.field_development.onshore_layout.screen_flowline`.

Usage
-----
>>> from digitalmodel.field_development.layout_model import (
...     build_layout_model, load_layout_config,
... )
>>> config = load_layout_config(
...     "src/digitalmodel/field_development/data/offshore_demo_field.yml"
... )  # doctest: +SKIP
>>> model = build_layout_model(config, base_dir="...")  # doctest: +SKIP
>>> model.connections[0].route_length_m  # doctest: +SKIP
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Optional

import numpy as np
import yaml

from digitalmodel.common import validate
from digitalmodel.common.validate import finite, in_range, positive
from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    SimplifiedCatenarySolver,
)

from .onshore_layout import TerrainGrid, _drape_leg, build_terrain

# --- schema vocabulary -------------------------------------------------------
#: Recognized asset kinds (surface-placed field infrastructure). The renewables
#: extension (#1513) adds ``wind_turbine`` (fixed-bottom or floating via
#: ``subtype``; rated electrical output via ``rated_power_mw``) and
#: ``offshore_substation`` (array-collection / export transformer platform).
ASSET_KINDS = frozenset(
    {
        "host",
        "vessel",
        "well",
        "tree",
        "manifold",
        "wind_turbine",
        "offshore_substation",
    }
)
#: Recognized connection kinds (routed links between assets). ``array_cable``
#: (inter-array power collection) and ``export_cable`` (substation-to-shore/host
#: transmission) are ELECTRICAL kinds (#1513): they carry ``voltage_kv`` and an
#: optional ``conductor_size_mm2`` — the same conductor cross-section vocabulary
#: (IEC 60228 sizes in mm^2) used by the cable screens in
#: :mod:`digitalmodel.field_development.screening` (``size_cable``).
CONNECTION_KINDS = frozenset(
    {"jumper", "flowline", "pipeline", "umbilical", "array_cable", "export_cable"}
)
#: Electrical connection kinds: endpoints must be electrical-capable assets.
ELECTRICAL_CONNECTION_KINDS = frozenset({"array_cable", "export_cable"})
#: Asset kinds that can terminate an electrical connection. ``host`` is
#: included so an export cable can land at a shore/host tie-in.
ELECTRICAL_ASSET_KINDS = frozenset({"wind_turbine", "offshore_substation", "host"})
#: Power-only asset kinds: no bore, so flow/controls connections (jumper,
#: flowline, pipeline, umbilical) may NOT terminate here — power to/from these
#: assets travels on electrical connections only.
_POWER_ONLY_ASSET_KINDS = frozenset({"wind_turbine", "offshore_substation"})

_REQUIRED_SECTIONS = ("field", "assets", "connections")
_TRACER_SECTIONS = ("host", "wells", "flowlines")

_ASSET_KNOWN_KEYS = frozenset(
    {
        "id",
        "kind",
        "subtype",
        "name",
        "x_m",
        "y_m",
        "z_m",
        "rate_m3_per_day",
        "rated_power_mw",
    }
)
_CONNECTION_KNOWN_KEYS = frozenset(
    {
        "id",
        "kind",
        "from",
        "to",
        "waypoints",
        "inner_diameter_m",
        "roughness_m",
        "voltage_kv",
        "conductor_size_mm2",
        "riser_shape",
        "riser_hangoff_deg",
    }
)

_DEFAULT_SAMPLE_SPACING_M = 25.0
# Screening assumption, not a designed value; override with riser_hangoff_deg.
_DEFAULT_RISER_HANGOFF_DEG = 30.0  # measured from vertical


# ---------------------------------------------------------------------------
# Typed model
# ---------------------------------------------------------------------------


@dataclass
class LayoutAsset:
    """A field asset placed on (or above) the terrain/bathymetry surface.

    ``on_surface`` is True when ``z_m`` was draped from the surface; False
    when the config gave an explicit ``z_m`` (e.g. a floating host at the
    waterline, ``z_m: 0.0``, above negative-elevation bathymetry).
    """

    asset_id: str
    kind: str  # one of ASSET_KINDS
    x_m: float
    y_m: float
    z_m: float
    name: str = ""
    subtype: str = ""
    on_surface: bool = True
    rate_m3_per_day: Optional[float] = None
    rated_power_mw: Optional[float] = None
    properties: dict[str, Any] = field(default_factory=dict)


@dataclass
class RoutedConnection:
    """A routed connection: piecewise straight plan legs draped over the surface.

    ``route_length_m`` is the TRUE 3D polyline length (sum of straight-segment
    lengths of the sampled, draped path) — never shorter than
    ``plan_length_m``. ``elevation_change_m`` is ``z_to - z_from``.
    """

    connection_id: str
    kind: str  # one of CONNECTION_KINDS
    from_id: str
    to_id: str
    path_xyz_m: np.ndarray = field(repr=False)  # (n, 3) sampled polyline
    waypoints_plan_m: list[tuple[float, float]] = field(default_factory=list)
    plan_length_m: float = 0.0
    route_length_m: float = 0.0
    elevation_change_m: float = 0.0
    inner_diameter_m: Optional[float] = None
    roughness_m: Optional[float] = None
    voltage_kv: Optional[float] = None
    conductor_size_mm2: Optional[float] = None
    properties: dict[str, Any] = field(default_factory=dict)
    riser_shape: str = "straight"
    riser_hangoff_deg: Optional[float] = None


@dataclass
class FieldLayoutModel:
    """Typed layout of one field: surface + placed assets + routed connections."""

    name: str
    surface: TerrainGrid
    surface_spec: dict[str, Any]
    assets: list[LayoutAsset]
    connections: list[RoutedConnection]
    sample_spacing_m: float = _DEFAULT_SAMPLE_SPACING_M
    metadata: dict[str, Any] = field(default_factory=dict)

    def asset(self, asset_id: str) -> LayoutAsset:
        """Return the asset with ``asset_id`` (KeyError if absent)."""
        for a in self.assets:
            if a.asset_id == asset_id:
                return a
        raise KeyError(asset_id)

    def assets_of_kind(self, kind: str) -> list[LayoutAsset]:
        """All assets of one kind (e.g. ``\"well\"``)."""
        return [a for a in self.assets if a.kind == kind]

    def connections_of_kind(self, kind: str) -> list[RoutedConnection]:
        """All connections of one kind (e.g. ``\"flowline\"``)."""
        return [c for c in self.connections if c.kind == kind]


# ---------------------------------------------------------------------------
# Config loading + normalization (tracer schema back-compat)
# ---------------------------------------------------------------------------


def _normalize_tracer_config(config: dict[str, Any]) -> dict[str, Any]:
    """Map the #1508 tracer schema onto the generalized assets/connections form.

    Tracer: ``host`` (single mapping) + ``wells`` + ``flowlines`` (with
    ``from_well``/``to``). Generalized: ``assets`` + ``connections``.
    Unrelated sections (fluid, screening, plot, scene_export, ...) pass
    through untouched.
    """
    normalized = {k: v for k, v in config.items() if k not in _TRACER_SECTIONS}
    host = dict(config["host"])
    host["kind"] = "host"
    assets: list[dict[str, Any]] = [host]
    for well in config["wells"]:
        w = dict(well)
        w["kind"] = "well"
        assets.append(w)
    connections: list[dict[str, Any]] = []
    for fl in config["flowlines"]:
        c = dict(fl)
        c["kind"] = "flowline"
        c["from"] = c.pop("from_well")
        connections.append(c)
    normalized["assets"] = assets
    normalized["connections"] = connections
    return normalized


def load_layout_config(config_path: str | Path) -> dict[str, Any]:
    """Load + validate a field-layout YAML config, normalized to the full schema.

    Accepts either the generalized schema (``assets`` + ``connections`` +
    ``surface``) or the #1508 tracer schema (``host`` + ``wells`` +
    ``flowlines`` + ``terrain``), which is normalized into the generalized
    form. The returned mapping always has ``field``, ``surface``, ``assets``,
    ``connections``.
    """
    path = Path(config_path)
    with open(path, "r", encoding="utf-8") as fh:
        config = yaml.safe_load(fh)
    if not isinstance(config, dict):
        raise ValueError(f"config {path} did not parse to a mapping")
    return normalize_layout_config(config, source=str(path))


def normalize_layout_config(
    config: dict[str, Any], source: str = "<config>"
) -> dict[str, Any]:
    """Validate a parsed config mapping and normalize it to the full schema."""
    if "assets" not in config and all(k in config for k in _TRACER_SECTIONS):
        config = _normalize_tracer_config(config)
    # `surface` is the canonical section name; `terrain` (tracer) is an alias.
    if "surface" not in config and "terrain" in config:
        config = dict(config)
        config["surface"] = config.pop("terrain")
    missing = [k for k in (*_REQUIRED_SECTIONS, "surface") if k not in config]
    if missing:
        raise ValueError(f"config {source} missing required sections: {missing}")
    if not config["assets"]:
        raise ValueError(f"config {source} must define at least one asset")
    if config["connections"] is None:
        config = dict(config)
        config["connections"] = []
    _validate_schema(config, source)
    return config


def _validate_schema(config: dict[str, Any], source: str) -> None:
    """Schema-level checks: kinds, unique ids, connectivity (no dangling refs),
    and electrical compatibility (cables only between electrical-capable assets;
    flow/controls links never terminate at power-only assets)."""
    kind_by_id: dict[str, str] = {}
    for spec in config["assets"]:
        asset_id = str(spec.get("id"))
        kind = spec.get("kind")
        if kind not in ASSET_KINDS:
            raise ValueError(
                f"{source}: asset {asset_id!r} has unknown kind {kind!r}; "
                f"expected one of {sorted(ASSET_KINDS)}"
            )
        if asset_id in kind_by_id:
            raise ValueError(f"{source}: duplicate asset id {asset_id!r}")
        kind_by_id[asset_id] = str(kind)
        for key in ("x_m", "y_m"):
            if key not in spec:
                raise ValueError(f"{source}: asset {asset_id!r} missing {key!r}")
        rated_power = spec.get("rated_power_mw")
        if rated_power is not None and _finite_value("rated_power_mw", rated_power) <= 0.0:
            raise ValueError(
                f"{source}: asset {asset_id!r} rated_power_mw must be > 0 "
                f"(got {rated_power})"
            )
    connection_ids: set[str] = set()
    for spec in config["connections"]:
        conn_id = str(spec.get("id"))
        kind = spec.get("kind")
        if kind not in CONNECTION_KINDS:
            raise ValueError(
                f"{source}: connection {conn_id!r} has unknown kind {kind!r}; "
                f"expected one of {sorted(CONNECTION_KINDS)}"
            )
        if conn_id in connection_ids:
            raise ValueError(f"{source}: duplicate connection id {conn_id!r}")
        connection_ids.add(conn_id)
        for end in ("from", "to"):
            ref = str(spec.get(end))
            if ref not in kind_by_id:
                raise ValueError(
                    f"{source}: connection {conn_id!r} references unknown "
                    f"asset {ref!r} (dangling {end!r} reference)"
                )
        _validate_electrical(spec, conn_id, str(kind), kind_by_id, source)


def _validate_electrical(
    spec: dict[str, Any],
    conn_id: str,
    kind: str,
    kind_by_id: dict[str, str],
    source: str,
) -> None:
    """Electrical-compatibility rules for one connection (#1513).

    1. Electrical connections (``array_cable``, ``export_cable``) may only
       connect electrical-capable assets (:data:`ELECTRICAL_ASSET_KINDS`).
    2. Non-electrical connections (flow/controls) may never terminate at a
       power-only asset (``wind_turbine``, ``offshore_substation``) — there is
       no bore to connect to.
    3. ``voltage_kv``, when given, must be positive (electrical kinds only).
    """
    electrical = kind in ELECTRICAL_CONNECTION_KINDS
    for end in ("from", "to"):
        ref = str(spec.get(end))
        ref_kind = kind_by_id[ref]
        if electrical and ref_kind not in ELECTRICAL_ASSET_KINDS:
            raise ValueError(
                f"{source}: {kind} connection {conn_id!r} may only connect "
                f"electrical-capable assets ({sorted(ELECTRICAL_ASSET_KINDS)}); "
                f"{end!r} asset {ref!r} is a {ref_kind!r}"
            )
        if not electrical and ref_kind in _POWER_ONLY_ASSET_KINDS:
            raise ValueError(
                f"{source}: {kind} connection {conn_id!r} cannot terminate at "
                f"power-only asset {ref!r} ({ref_kind!r}); use an electrical "
                f"connection ({sorted(ELECTRICAL_CONNECTION_KINDS)})"
            )
    if spec.get("conductor_size_mm2") is not None:
        _positive_value("conductor_size_mm2", spec["conductor_size_mm2"])
    voltage = spec.get("voltage_kv")
    if voltage is not None:
        if not electrical:
            raise ValueError(
                f"{source}: connection {conn_id!r} ({kind}) carries voltage_kv "
                f"but is not an electrical kind "
                f"({sorted(ELECTRICAL_CONNECTION_KINDS)})"
            )
        if _finite_value("voltage_kv", voltage) <= 0.0:
            raise ValueError(
                f"{source}: connection {conn_id!r} voltage_kv must be > 0 "
                f"(got {voltage})"
            )


# ---------------------------------------------------------------------------
# Layout engine: placement + waypoint routing
# ---------------------------------------------------------------------------


def _positive_value(key: str, value: Any) -> float | None:
    if value is None:
        return None
    try:
        return validate.positive(key, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _finite_value(key: str, value: Any) -> float:
    try:
        return finite(key, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _non_negative_value(key: str, value: Any) -> float | None:
    if value is None:
        return None
    try:
        return validate.non_negative(key, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _place_asset(spec: dict[str, Any], surface: TerrainGrid) -> LayoutAsset:
    """Place one asset: drape onto the surface unless an explicit z_m is given."""
    x, y = float(spec["x_m"]), float(spec["y_m"])
    if "z_m" in spec:
        z = _finite_value(f"asset {spec['id']!r} z_m", spec["z_m"])
        on_surface = False
    else:
        z, on_surface = surface.elevation_at(x, y), True
    rate = spec.get("rate_m3_per_day")
    rated_power = spec.get("rated_power_mw")
    extras = {k: v for k, v in spec.items() if k not in _ASSET_KNOWN_KEYS}
    return LayoutAsset(
        asset_id=str(spec["id"]),
        kind=str(spec["kind"]),
        x_m=x,
        y_m=y,
        z_m=z,
        name=str(spec.get("name", spec["id"])),
        subtype=str(spec.get("subtype", "")),
        on_surface=on_surface,
        rate_m3_per_day=_non_negative_value(
            f"asset {spec['id']!r} rate_m3_per_day", rate
        ),
        rated_power_mw=_positive_value("rated_power_mw", rated_power),
        properties=extras,
    )


def _catenary_riser_polyline(
    p_prev_xy: tuple[float, float],
    host_xyz: tuple[float, float, float],
    water_depth_m: float,
    hangoff_deg: float,
    sample_spacing_m: float,
) -> np.ndarray | None:
    """The existing solver's screening catenary is sampled, or fallback is requested.

    The returned chord polyline under-reads the true arc. At 25 metres
    spacing, for a flat seabed 100 metres below the host and a hang-off
    angle of 30 degrees from vertical, seven chords measure 173.050510
    metres against an analytic arc of 173.205081 metres: an under-read of
    0.089 percent (two significant figures).

    The curve uses the flat-seabed datum ``host_xyz[2] - water_depth_m``.
    In ``route_connection``, this is the seabed elevation under the host;
    on a sloping seabed, touchdown at that datum may lie off the terrain.
    """
    if not math.isfinite(water_depth_m) or water_depth_m <= 0:
        return None
    try:
        result = SimplifiedCatenarySolver().solve_from_angle(
            angle_deg=hangoff_deg, vertical_distance=water_depth_m
        )
    except (ValueError, TypeError, ArithmeticError):
        return None
    arc, span = result.arc_length, result.horizontal_distance
    radius = result.bend_radius
    if radius is None:
        return None
    approach = np.asarray(host_xyz[:2]) - np.asarray(p_prev_xy)
    leg_length = float(np.linalg.norm(approach))
    if (
        not all(math.isfinite(v) and v > 0 for v in (arc, span, radius))
        or leg_length == 0
        or (span > leg_length and not math.isclose(span, leg_length, rel_tol=1e-12))
    ):
        return None
    direction = approach / leg_length
    n_segments = max(1, int(math.ceil(arc / sample_spacing_m)))
    xs = np.linspace(0.0, span, n_segments + 1)
    xy = np.asarray(host_xyz[:2]) - (span - xs[:, None]) * direction
    if math.isclose(span, leg_length, rel_tol=1e-12):
        xy[0] = p_prev_xy
    zs = host_xyz[2] - water_depth_m + radius * (np.cosh(xs / radius) - 1)
    curve = np.column_stack([xy, zs])
    if not np.isfinite(curve).all():
        return None
    curve[-1] = host_xyz
    return curve


def route_connection(
    spec: dict[str, Any],
    assets: dict[str, LayoutAsset],
    surface: TerrainGrid,
    sample_spacing_m: float = _DEFAULT_SAMPLE_SPACING_M,
) -> RoutedConnection:
    """One connection is routed: from-asset -> waypoints... -> to-asset.

    Piecewise straight in plan; every leg is sampled and draped over the
    surface. If an endpoint asset has an explicit (off-surface) ``z_m`` —
    e.g. a floating host at the waterline — the endpoint sample takes that
    elevation, so the final segment rises straight from the last draped
    sample to the asset by default. For an off-surface to-asset, opt-in
    ``riser_shape: catenary`` replaces the final approach with a sampled
    simplified catenary. ``riser_hangoff_deg`` defaults to 30 degrees from
    vertical, a screening assumption. Degenerate geometry retains the straight
    stand-in. These are geometric screens, not designed riser analyses.
    Lengths are true 3D polyline lengths.

    The non-catenary (``straight``) path is a stand-in whose length depends
    on ``sample_spacing_m``. It runs along the seabed to the last sample
    before the host, then rises in one segment; it is not the direct line
    between the endpoints. For the flat-seabed reference case (100 metres
    below the host, 300 metres plan span, 30 degrees from vertical), the
    catenary route is shorter than this stand-in at fine spacing and longer
    than the direct line between the endpoints.

    The catenary uses a flat-seabed datum at the host: the seabed elevation
    under the host. Touchdown is placed at that datum and may lie off the
    terrain on a sloping seabed.
    """
    sample_spacing_m = positive("sample_spacing_m", sample_spacing_m)
    riser_shape = spec.get("riser_shape", "straight")
    hangoff = spec.get("riser_hangoff_deg")
    if "riser_hangoff_deg" in spec:
        hangoff = in_range("riser_hangoff_deg", hangoff, 0, 90,
                           low_inclusive=False, high_inclusive=False)
    if riser_shape not in ("straight", "catenary"):
        raise ValueError(
            f"unknown riser_shape {riser_shape!r}; expected 'straight' or 'catenary'"
        )
    from_id, to_id = str(spec["from"]), str(spec["to"])
    for ref in (from_id, to_id):
        if ref not in assets:
            raise ValueError(
                f"connection {spec.get('id')!r} references unknown asset {ref!r}"
            )
    a, b = assets[from_id], assets[to_id]
    conn = spec.get("id")
    waypoints = [
        (
            _finite_value(f"connection {conn!r} waypoint {i} x_m", w["x_m"]),
            _finite_value(f"connection {conn!r} waypoint {i} y_m", w["y_m"]),
        )
        for i, w in enumerate(spec.get("waypoints") or [])
    ]
    plan_points = [(a.x_m, a.y_m), *waypoints, (b.x_m, b.y_m)]

    legs = []
    for p0, p1 in zip(plan_points[:-1], plan_points[1:]):
        # Off-surface endpoints use the specified spacing to define the riser.
        leg = _drape_leg(surface, p0, p1, sample_spacing_m,
                         include_crossings=a.on_surface and b.on_surface)
        legs.append(leg if not legs else leg[1:])  # drop duplicate joint point
    path = np.vstack(legs)

    if not b.on_surface and riser_shape == "catenary":
        seabed_z = surface.elevation_at(b.x_m, b.y_m)
        curve = _catenary_riser_polyline(
            plan_points[-2], (b.x_m, b.y_m, b.z_m), b.z_m - seabed_z,
            hangoff if hangoff is not None else _DEFAULT_RISER_HANGOFF_DEG,
            sample_spacing_m,
        )
        if curve is not None and tuple(curve[0, :2]) == plan_points[-2]:
            # Touchdown coincides with the last waypoint or starting asset.
            path = np.vstack([*legs[:-1], curve[1:]]) if len(legs) > 1 else curve
        elif curve is not None:
            seabed_leg = _drape_leg(
                surface, plan_points[-2], tuple(curve[0, :2]), sample_spacing_m,
                include_crossings=False,
            )
            seabed_leg[-1] = curve[0]  # share the exact touchdown point
            prefix = [*legs[:-1], seabed_leg if len(legs) == 1 else seabed_leg[1:]]
            path = np.vstack([*prefix, curve[1:]])

    # Endpoint elevation overrides (off-surface assets, e.g. floating hosts).
    if not a.on_surface:
        path[0, 2] = a.z_m
    if not b.on_surface:
        path[-1, 2] = b.z_m

    plan_length = sum(
        math.hypot(p1[0] - p0[0], p1[1] - p0[1])
        for p0, p1 in zip(plan_points[:-1], plan_points[1:])
    )
    seg = np.diff(path, axis=0)
    route_length = float(np.sum(np.sqrt(np.sum(seg**2, axis=1))))

    diameter = _positive_value(
        f"connection {conn!r} inner_diameter_m", spec.get("inner_diameter_m")
    )
    roughness = _non_negative_value(
        f"connection {conn!r} roughness_m", spec.get("roughness_m")
    )
    voltage = spec.get("voltage_kv")
    conductor = spec.get("conductor_size_mm2")
    extras = {k: v for k, v in spec.items() if k not in _CONNECTION_KNOWN_KEYS}
    return RoutedConnection(
        connection_id=str(spec["id"]),
        kind=str(spec["kind"]),
        from_id=from_id,
        to_id=to_id,
        path_xyz_m=path,
        waypoints_plan_m=waypoints,
        plan_length_m=plan_length,
        route_length_m=route_length,
        elevation_change_m=float(path[-1, 2] - path[0, 2]),
        inner_diameter_m=diameter,
        roughness_m=roughness,
        voltage_kv=_positive_value("voltage_kv", voltage),
        conductor_size_mm2=_positive_value("conductor_size_mm2", conductor),
        riser_shape=riser_shape,
        riser_hangoff_deg=hangoff,
        properties=extras,
    )


def build_layout_model(
    config: dict[str, Any], base_dir: str | Path = "."
) -> FieldLayoutModel:
    """Build the typed field-layout model from a normalized config mapping.

    ``base_dir`` resolves relative data paths inside the config (e.g. a
    ``csv_grid`` surface file) — pass the config file's parent directory.
    """
    config = normalize_layout_config(config)
    surface_spec = config["surface"]
    surface = build_terrain(surface_spec, Path(base_dir))

    assets = [_place_asset(spec, surface) for spec in config["assets"]]
    asset_map = {a.asset_id: a for a in assets}

    routing = config.get("routing") or {}
    sample_spacing = positive(
        "sample_spacing_m", routing.get("sample_spacing_m", _DEFAULT_SAMPLE_SPACING_M)
    )
    connections = [
        route_connection(spec, asset_map, surface, sample_spacing)
        for spec in config["connections"]
    ]

    field_section = dict(config["field"])
    name = str(field_section.pop("name"))
    return FieldLayoutModel(
        name=name,
        surface=surface,
        surface_spec=dict(surface_spec),
        assets=assets,
        connections=connections,
        sample_spacing_m=sample_spacing,
        metadata=field_section,
    )


# ---------------------------------------------------------------------------
# Round-trip export + summary
# ---------------------------------------------------------------------------


def layout_model_to_config(model: FieldLayoutModel) -> dict[str, Any]:
    """Emit the model back as a normalized, YAML-serializable config mapping.

    Round-trip property: ``build_layout_model(layout_model_to_config(m))``
    rebuilds an equivalent model (same ids, kinds, coordinates, routes).
    """
    assets = []
    for a in model.assets:
        spec: dict[str, Any] = {
            "id": a.asset_id,
            "kind": a.kind,
            "x_m": a.x_m,
            "y_m": a.y_m,
        }
        if a.name and a.name != a.asset_id:
            spec["name"] = a.name
        if a.subtype:
            spec["subtype"] = a.subtype
        if not a.on_surface:
            spec["z_m"] = a.z_m
        if a.rate_m3_per_day is not None:
            spec["rate_m3_per_day"] = a.rate_m3_per_day
        if a.rated_power_mw is not None:
            spec["rated_power_mw"] = a.rated_power_mw
        spec.update(a.properties)
        assets.append(spec)
    connections = []
    for c in model.connections:
        cspec: dict[str, Any] = {
            "id": c.connection_id,
            "kind": c.kind,
            "from": c.from_id,
            "to": c.to_id,
        }
        if c.waypoints_plan_m:
            cspec["waypoints"] = [{"x_m": x, "y_m": y} for x, y in c.waypoints_plan_m]
        if c.inner_diameter_m is not None:
            cspec["inner_diameter_m"] = c.inner_diameter_m
        if c.roughness_m is not None:
            cspec["roughness_m"] = c.roughness_m
        if c.voltage_kv is not None:
            cspec["voltage_kv"] = c.voltage_kv
        if c.conductor_size_mm2 is not None:
            cspec["conductor_size_mm2"] = c.conductor_size_mm2
        if c.riser_shape != "straight":
            cspec["riser_shape"] = c.riser_shape
        if c.riser_hangoff_deg is not None:
            cspec["riser_hangoff_deg"] = c.riser_hangoff_deg
        cspec.update(c.properties)
        connections.append(cspec)
    return {
        "field": {"name": model.name, **model.metadata},
        "surface": dict(model.surface_spec),
        "assets": assets,
        "connections": connections,
        "routing": {"sample_spacing_m": model.sample_spacing_m},
    }


def layout_summary(model: FieldLayoutModel) -> dict[str, Any]:
    """JSON-able summary: surface ranges, assets by kind, per-connection lengths."""
    surface = model.surface
    by_kind: dict[str, int] = {}
    for a in model.assets:
        by_kind[a.kind] = by_kind.get(a.kind, 0) + 1
    return {
        "field": model.name,
        "surface": {
            "source": surface.source,
            "x_range_m": [float(surface.x_m[0]), float(surface.x_m[-1])],
            "y_range_m": [float(surface.y_m[0]), float(surface.y_m[-1])],
            "z_range_m": [float(surface.z_m.min()), float(surface.z_m.max())],
            "is_subsea": bool(surface.z_m.max() <= 0.0),
        },
        "assets_by_kind": by_kind,
        "assets": [
            {
                "id": a.asset_id,
                "kind": a.kind,
                "x_m": a.x_m,
                "y_m": a.y_m,
                "z_m": round(a.z_m, 3),
                "on_surface": a.on_surface,
            }
            for a in model.assets
        ],
        "connections": [
            {
                "id": c.connection_id,
                "kind": c.kind,
                "from": c.from_id,
                "to": c.to_id,
                "n_waypoints": len(c.waypoints_plan_m),
                "plan_length_m": round(c.plan_length_m, 2),
                "route_length_m": round(c.route_length_m, 2),
                "elevation_change_m": round(c.elevation_change_m, 2),
            }
            for c in model.connections
        ],
    }


def build_layout_model_from_file(config_path: str | Path) -> FieldLayoutModel:
    """Convenience: load + normalize + build in one call (paths resolve
    against the config file's directory)."""
    path = Path(config_path)
    config = load_layout_config(path)
    return build_layout_model(config, base_dir=path.parent)
