"""C.3 lumped-body rows for the riser model-data appendix (SI units).

Source: Orcina online help, "Morison's equation", retrieved 2026-12-24.
Added mass = Ca * Delta, Delta = rho * V the displaced fluid mass; drag term
rho * Cd * A / 2 with A the drag area. Values are taken as supplied per local
body direction x, y, z; no coefficient, area or position is inferred.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import dataclass, field

from digitalmodel.common import validate

DIRECTIONS = ("x", "y", "z")
LUMPED_UNITS = {
    "elevation_m": "m", "mass_kg": "kg", "displaced_volume_m3": "m^3",
    "displaced_mass_kg": "kg", "added_mass_kg": "kg",
    "total_inertial_mass_kg": "kg", "cd_area_m2": "m^2",
    "drag_factor_kg_m": "kg/m", "cog_m": "m", "cob_m": "m",
}


@dataclass(frozen=True)
class LumpedBodySnapshot:
    """Explicit body properties at one line elevation.

    Domain: elevation finite and on the line (ends included); mass_kg and
    displaced_volume_m3 finite, non-negative; per-direction ca, added_mass_kg,
    cd and drag_area_m2 finite, non-negative, keyed x/y/z, and a direction may
    give Ca or added mass, not both. cog_m/cob_m are None or three finite
    coordinates in the body frame. An absent direction value is NOT_EVALUATED.
    """

    body_id: str
    elevation_m: float
    model_sha256: str
    source: str
    mass_kg: float
    displaced_volume_m3: float
    ca: Mapping[str, float] = field(default_factory=dict)
    added_mass_kg: Mapping[str, float] = field(default_factory=dict)
    cd: Mapping[str, float] = field(default_factory=dict)
    drag_area_m2: Mapping[str, float] = field(default_factory=dict)
    cog_m: tuple[float, float, float] | None = None
    cob_m: tuple[float, float, float] | None = None


def _per_direction(name: str, values: Mapping[str, float]) -> dict:
    if not isinstance(values, Mapping) or set(values) - set(DIRECTIONS):
        raise ValueError(f"{name} must map directions {DIRECTIONS} to values")
    return {k: validate.non_negative(f"{name}[{k}]", v) for k, v in values.items()}


def _point(name: str, value) -> list | None:
    if value is None:
        return None
    if isinstance(value, (str, bytes)) or len(value) != 3:
        raise ValueError(f"{name} must hold three coordinates")
    return [validate.finite(f"{name}[{i}]", v) for i, v in enumerate(value)]


def _within(value: float, low: float, high: float) -> bool:
    on_edge = any(math.isclose(value, edge, rel_tol=1e-9, abs_tol=1e-12)
                  for edge in (low, high))
    return on_edge or low < value < high


def _row(body: LumpedBodySnapshot, digest, density, top, bottom) -> dict:
    if not isinstance(body.body_id, str) or not body.body_id.strip():
        raise ValueError("body_id must be non-empty text")
    if not isinstance(body.source, str) or not body.source.strip():
        raise ValueError("lumped body source must be non-empty text")
    if body.model_sha256 != digest:
        raise ValueError("lumped body model digest differs from supplied model bytes")
    elevation = validate.finite("elevation_m", body.elevation_m)
    if not _within(elevation, bottom, top):
        raise ValueError("lumped body elevation lies outside the line")
    mass = validate.non_negative("mass_kg", body.mass_kg)
    volume = validate.non_negative("displaced_volume_m3", body.displaced_volume_m3)
    ca, supplied = _per_direction("ca", body.ca), _per_direction(
        "added_mass_kg", body.added_mass_kg)
    cd, area = _per_direction("cd", body.cd), _per_direction(
        "drag_area_m2", body.drag_area_m2)
    if ca.keys() & supplied.keys():
        raise ValueError("a direction may give Ca or added mass, not both")
    displaced = density * volume
    directions = {}
    for k in DIRECTIONS:
        added = ca[k] * displaced if k in ca else supplied.get(k)
        cd_area = cd[k] * area[k] if k in cd and k in area else None
        directions[k] = {
            "added_mass_kg": added,
            "added_mass_status": ("CALCULATED" if k in ca else "SUPPLIED"
                                  if k in supplied else "NOT_EVALUATED"),
            "total_inertial_mass_kg": None if added is None else mass + added,
            "cd_area_m2": cd_area,
            "drag_factor_kg_m": None if cd_area is None else density * cd_area / 2,
            "drag_status": "NOT_EVALUATED" if cd_area is None else "CALCULATED",
        }
    return {"body_id": body.body_id, "elevation_m": elevation,
            "source": body.source, "mass_kg": mass,
            "displaced_volume_m3": volume, "displaced_mass_kg": displaced,
            "directions": directions, "cog_m": _point("cog_m", body.cog_m),
            "cob_m": _point("cob_m", body.cob_m)}


def lumped_body_table(bodies, digest, density, top_m, bottom_m) -> dict:
    """Return C.3 lumped-body rows, top to bottom, for the given line extent."""
    density = validate.positive("density", density)
    rows = [_row(body, digest, density, top_m, bottom_m) for body in bodies]
    if len({row["body_id"] for row in rows}) != len(rows):
        raise ValueError("lumped body_id values must be unique")
    rows.sort(key=lambda row: row["elevation_m"], reverse=True)
    for row in rows:
        for value in [row["displaced_mass_kg"], *(
                v for d in row["directions"].values() for v in d.values()
                if isinstance(v, float))]:
            validate.finite("lumped body result", value)
    return {"caption": f"Lumped bodies; model SHA-256 {digest}",
            "units": dict(LUMPED_UNITS), "rows": rows}
