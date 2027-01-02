# ABOUTME: Tank capacity tables from tank geometry: sounding/ullage vs volume, VCG/LCG/TCG and
# ABOUTME: free-surface inertia at a trim/heel attitude, written in the tank_gauging format
"""
Tank capacity tables from geometry (issue #4929).

:mod:`tank_gauging` reads calibration tables but cannot make them. This module makes them from
the tank's closed mesh (a :class:`~compartment_flooding.ClosedBody`, e.g. a
:func:`~compartment_flooding.hull_trimmed_box`), on the same clipper as the hydrostatics:

* :func:`capacity_table` gives, at one attitude (heel, trim), for each sounding: ullage, liquid
  volume, its centroid (VCG above the keel, LCG from the aft perpendicular, TCG positive to
  port) and the free-surface second moments ``i_t`` (about the longitudinal axis through the
  surface centroid, the free-surface moment per unit density) and ``i_l``.
* :meth:`TankTable.calibration_table` / :meth:`TankTable.write_calibration` give the
  ``tank_gauging`` :class:`~tank_gauging.CalibrationTable` and its CSV/YAML file format
  (depth_m, volume_m3); :meth:`TankTable.write_csv` writes every column.
* :func:`free_surface_moment_at_heel` gives the large-angle free-surface heeling moment of a
  fixed liquid volume: ``rho V (g_phi - g_0) . e_t`` with ``e_t`` the earth-horizontal
  transverse direction, and the effective ``FSM = M / sin(phi)`` that reduces to ``rho i_t`` at
  small heel. The wall-sided rectangular value is ``rho l b^3 / 12 (1 + tan^2(phi) / 2)``.

Sounding convention: the sounding is measured on the ship's vertical (hull-frame z) through
the sounding point ``(x, y)`` from the datum ``z = datum_z`` (default the tank bottom) to the
liquid surface; ullage is ``reference_height - sounding``. The liquid surface is
earth-horizontal: the plane ``n . p = d`` with the :mod:`heeled_hydrostatics` normal (heel
positive to starboard, trim angle positive by the head). A row whose surface lies wholly
below or above the tank holds the empty or full volume with no free surface.

Structure deduction: ``permeability`` (e.g. 0.98 for internal framing) scales volume and
free-surface moments; centroids are taken from the gross geometry.
"""

from __future__ import annotations

import csv
import math
from dataclasses import dataclass
from pathlib import Path
from typing import Optional, Sequence

import numpy as np

from digitalmodel.naval_architecture._checks import positive

from .compartment_flooding import ClosedBody, _as_body, body_below
from .heeled_hydrostatics import _plane_normal
from .mesh_geometry import MeshContractError
from .tank_gauging.calibration import CalibrationTable

__all__ = ["TankRow", "TankTable", "FreeSurfaceAtHeel", "capacity_table",
           "free_surface_moment_at_heel"]

_COLUMNS = ("sounding_m", "ullage_m", "volume_m3", "vcg_m", "lcg_m", "tcg_m", "i_t_m4", "i_l_m4")


@dataclass(frozen=True)
class TankRow:
    sounding_m: float
    ullage_m: float
    volume_m3: float
    vcg_m: Optional[float]          # None when empty
    lcg_m: Optional[float]
    tcg_m: Optional[float]
    i_t_m4: float                   # 0 when empty or pressed full
    i_l_m4: float

    def fsm_t_m(self, density_t_m3: float) -> float:
        """Free-surface moment rho i_t (t m) for the screener's :class:`WeightItem`."""
        positive(density_t_m3=density_t_m3)
        return float(density_t_m3) * self.i_t_m4


@dataclass(frozen=True)
class TankTable:
    """Capacity table at one attitude; rows by increasing sounding."""

    name: str
    rows: tuple[TankRow, ...]
    reference_height_m: float
    heel_deg: float
    trim_angle_deg: float
    sounding_point: tuple[float, float]
    datum_z_m: float
    permeability: float
    capacity_m3: float

    def calibration_table(self, reading_kind: str = "sounding") -> CalibrationTable:
        """The ``tank_gauging`` calibration (depth, volume), strictly monotonic.

        Rows with repeated volumes (empty below the surface, full above it at heel) are
        dropped except the last empty and the first full row, as the calibration format needs
        strict monotonicity; lookups stay bounded by the remaining rows.
        """
        pts = []
        for r in self.rows:
            if pts and r.volume_m3 <= pts[-1][1]:
                if r.volume_m3 == pts[-1][1] and pts[-1][1] == self.rows[0].volume_m3:
                    pts[-1] = (r.sounding_m, r.volume_m3)     # keep the last empty row
                continue
            pts.append((r.sounding_m, r.volume_m3))
        if reading_kind == "ullage":
            pts = [(self.reference_height_m - s, v) for s, v in reversed(pts)]
        elif reading_kind != "sounding":
            raise ValueError("reading_kind must be sounding or ullage")
        return CalibrationTable(tuple(pts), reading_kind, self.reference_height_m)

    def write_calibration(self, path, reading_kind: str = "sounding") -> Path:
        """Write the calibration in the ``tank_gauging`` CSV or YAML format (by suffix)."""
        path = Path(path)
        table = self.calibration_table(reading_kind)
        if path.suffix.lower() == ".csv":
            with path.open("w", encoding="utf-8", newline="") as fh:
                w = csv.writer(fh)
                w.writerow(["depth_m", "volume_m3"])
                w.writerows([[repr(d), repr(v)] for d, v in table.points])
        elif path.suffix.lower() in (".yaml", ".yml"):
            import yaml
            data = {"reading_kind": reading_kind,
                    "reference_height_m": float(self.reference_height_m),
                    "rows": [{"depth_m": float(d), "volume_m3": float(v)}
                             for d, v in table.points]}
            path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
        else:
            raise ValueError("calibration file must end in .csv, .yaml or .yml")
        return path

    def write_csv(self, path) -> Path:
        """Full capacity table with every column (blank centroid for an empty row)."""
        path = Path(path)
        with path.open("w", encoding="utf-8", newline="") as fh:
            fh.write(f"# tank {self.name}; heel {self.heel_deg:g} deg (+ starboard), trim "
                     f"{self.trim_angle_deg:g} deg (+ by head); sounding point "
                     f"x={self.sounding_point[0]:g} y={self.sounding_point[1]:g} m; datum "
                     f"z={self.datum_z_m:g} m; permeability {self.permeability:g}\n")
            w = csv.writer(fh)
            w.writerow(_COLUMNS)
            for r in self.rows:
                w.writerow(["" if getattr(r, c) is None else repr(getattr(r, c))
                            for c in _COLUMNS])
        return path


def _check_angle(name, value):
    v = float(value)
    if not math.isfinite(v) or abs(v) >= 90.0:
        raise MeshContractError(f"{name} must be finite and within +/-90 deg")
    return v


def capacity_table(
    tank,
    soundings_m: Optional[Sequence[float]] = None,
    *,
    name: str = "tank",
    sounding_point: Optional[Sequence[float]] = None,
    datum_z_m: Optional[float] = None,
    reference_height_m: Optional[float] = None,
    step_m: Optional[float] = None,
    heel_deg: float = 0.0,
    trim_angle_deg: float = 0.0,
    x_ap: float = 0.0,
    permeability: float = 1.0,
) -> TankTable:
    """Capacity table of a closed tank body at one attitude.

    ``sounding_point`` defaults to the plan centre of the tank's bounding box, ``datum_z_m`` to
    the tank bottom and ``reference_height_m`` to the tank height above the datum. Soundings
    default to ``step_m`` steps (default height / 50) from 0 to the reference height.
    LCG is ``x - x_ap``; VCG is hull-frame z (above the keel); TCG is y (positive to port).
    """
    body: ClosedBody = _as_body(tank)
    lo, hi = body.bounds
    mu = float(permeability)
    if not math.isfinite(mu) or not 0.0 < mu <= 1.0:
        raise MeshContractError("permeability must be in (0, 1]")
    xs, ys = ((0.5 * (lo[0] + hi[0]), 0.5 * (lo[1] + hi[1])) if sounding_point is None
              else (float(sounding_point[0]), float(sounding_point[1])))
    z0 = float(lo[2]) if datum_z_m is None else float(datum_z_m)
    href = float(hi[2]) - z0 if reference_height_m is None else float(reference_height_m)
    if not all(math.isfinite(v) for v in (xs, ys, z0, href, float(x_ap))) or href <= 0.0:
        raise MeshContractError("sounding point, datum and x_ap must be finite and the "
                                "reference height positive")
    phi = math.radians(_check_angle("heel_deg", heel_deg))
    theta = math.radians(_check_angle("trim_angle_deg", trim_angle_deg))
    if soundings_m is None:
        step = href / 50.0 if step_m is None else float(step_m)
        if not math.isfinite(step) or step <= 0.0:
            raise MeshContractError("step_m must be positive")
        k = int(math.floor(href / step + 1e-9))
        soundings = [i * step for i in range(k + 1)]
        if href - soundings[-1] > 1e-9 * href:
            soundings.append(href)
        else:
            soundings[-1] = href
    else:
        soundings = [float(s) for s in soundings_m]
    if not soundings or any(not math.isfinite(s) or not 0.0 <= s <= href for s in soundings) \
            or any(b <= a for a, b in zip(soundings, soundings[1:])):
        raise MeshContractError("soundings must increase strictly within [0, reference height]")

    n = _plane_normal(phi, theta)
    rows = []
    for s in soundings:
        d = float(n @ np.array([xs, ys, z0 + s]))
        cut = body_below(body, n, d)
        c = cut.centroid
        # a surface on the tank top is pressed full: no free surface
        wp = None if cut.volume_m3 >= body.volume_m3 * (1.0 - 1e-10) else cut.waterplane
        rows.append(TankRow(
            sounding_m=s, ullage_m=href - s, volume_m3=mu * cut.volume_m3,
            vcg_m=None if c is None else float(c[2]),
            lcg_m=None if c is None else float(c[0] - x_ap),
            tcg_m=None if c is None else float(c[1]),
            i_t_m4=0.0 if wp is None else mu * wp.i_trans_m4,
            i_l_m4=0.0 if wp is None else mu * wp.i_long_m4))
    return TankTable(name, tuple(rows), href, math.degrees(phi), math.degrees(theta),
                     (xs, ys), z0, mu, mu * body.volume_m3)


def _fill_plane(body: ClosedBody, n: np.ndarray, volume: float):
    heights = body.used_vertices() @ n
    lo, hi = float(heights.min()), float(heights.max())
    tol = 1e-12 * body.volume_m3
    d = 0.5 * (lo + hi)
    for _ in range(200):
        cut = body_below(body, n, d)
        f = cut.volume_m3 - volume
        if cut.state == "cut" and abs(f) <= tol:
            return d, cut
        if f < 0.0:
            lo = d
        else:
            hi = d
        d_new = d - f / cut.waterplane.area_m2 if cut.waterplane is not None else None
        d = d_new if d_new is not None and lo < d_new < hi else 0.5 * (lo + hi)
        if hi - lo <= 1e-15 * body.scale_diag:
            return d, cut
    raise MeshContractError(f"fill level for {volume!r} m^3 did not converge")


@dataclass(frozen=True)
class FreeSurfaceAtHeel:
    heel_deg: float
    volume_m3: float
    shift_m: float                  # horizontal transverse shift of the liquid centroid
    moment_t_m: float               # rho V shift: heeling moment of the shifted liquid
    effective_fsm_t_m: float        # moment / sin(heel); rho i_t at small heel
    i_t_m4: float                   # inertia of the heeled free surface


def free_surface_moment_at_heel(tank, volume_m3: float, heel_deg: float, *,
                                density_t_m3: float, permeability: float = 1.0
                                ) -> FreeSurfaceAtHeel:
    """Heeling moment of a fixed liquid volume shifted by heel (no trim).

    ``shift = (g_phi - g_0) . e_t`` with ``e_t = (0, -cos phi, sin phi)``, the direction in which
    a positive (starboard) heel moves the liquid; the moment reduces GZ by ``moment / W``.
    """
    body = _as_body(tank)
    rho = float(density_t_m3)
    mu = float(permeability)
    v = float(volume_m3)
    if not (math.isfinite(rho) and rho > 0.0) or not 0.0 < mu <= 1.0:
        raise MeshContractError("density must be positive and permeability in (0, 1]")
    if not 0.0 < v < mu * body.volume_m3:
        raise MeshContractError("volume must lie strictly between empty and full")
    phi = math.radians(_check_angle("heel_deg", heel_deg))
    gross = v / mu
    _, c0 = _fill_plane(body, _plane_normal(0.0, 0.0), gross)
    _, c1 = _fill_plane(body, _plane_normal(phi, 0.0), gross)
    et = np.array([0.0, -math.cos(phi), math.sin(phi)])
    shift = float((np.asarray(c1.centroid) - np.asarray(c0.centroid)) @ et)
    moment = rho * v * shift
    s = math.sin(phi)
    eff = moment / s if abs(s) > 1e-12 else rho * mu * c0.waterplane.i_trans_m4
    i_t = 0.0 if c1.waterplane is None else mu * c1.waterplane.i_trans_m4
    return FreeSurfaceAtHeel(math.degrees(phi), v, shift, moment, eff, i_t)
