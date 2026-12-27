"""Read the rotor of a windIO v2 turbine file, with units (digitalmodel #4820).

windIO is the open turbine format of IEA Wind Task 37. This module returns the
blade, hub and aerofoil data as they stand in the file: SI units (m, kg, N,
N.m2), angles in degrees. ``windio_orcaflex`` turns them into OrcaFlex data.

Section frame. The windIO v2.0 schema text says section x points to the trailing
edge and K44 is the flapwise stiffness. The published files do not follow that
text. In the IEA 15 MW and 22 MW files x points to the suction side and y to the
trailing edge, so K44 is edgewise, and the 15 MW values are the same numbers as
its published BeamDyn blade. That frame is used here. ``read_windio_rotor``
refuses a file whose thin sections are stiffer flapwise than edgewise, because
it was probably written to the schema text instead.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import numpy as np
import yaml

UNITS = {
    "grid": "-", "reference_axis": "m", "chord": "m", "twist": "deg",
    "thickness": "-", "section_offset_x": "m", "section_offset_y": "m",
    "mass": "kg/m", "centre_of_mass": "m", "inertia": "kg.m",
    "stiffness": "N, N.m, N.m2", "hub_radius": "m", "cone_angle": "deg",
    "hub_mass": "kg", "hub_inertia": "kg.m2", "hub_location": "m",
    "polar angle": "deg",
}
_TERMS = [(i, j) for i in range(6) for j in range(i, 6)]


class WindioError(ValueError):
    """The file is not a windIO v2 turbine this reader can use."""


_ORIENTATIONS = ("Upwind", "upwind", "UPWIND", "Downwind", "downwind", "DOWNWIND")


@dataclass
class Table:
    """Values against the windIO grid (0 at the blade root, 1 at the tip)."""

    grid: np.ndarray
    values: np.ndarray

    def at(self, grid: np.ndarray) -> np.ndarray:
        """Linear interpolation; works on rows of any shape."""
        flat = self.values.reshape(len(self.grid), -1)
        columns = [np.interp(grid, self.grid, c) for c in flat.T]
        return np.stack(columns, axis=-1).reshape(len(grid), *self.values.shape[1:])


@dataclass
class Aerofoil:
    """One aerofoil: relative thickness, aerodynamic centre and polar."""

    name: str
    thickness: float
    aerodynamic_centre: float
    polar: np.ndarray  # rows of angle (deg), lift, drag, moment
    spanwise_position: float | None = None


@dataclass
class WindioBlade:
    """Blade tables. ``stiffness`` rows are 6x6; ``inertia`` rows are
    i_edge, i_flap, i_cp about the reference axis."""

    reference_axis: Table
    chord: Table
    twist: Table
    thickness: Table
    section_offset_y: Table
    section_offset_x: Table
    mass: Table
    centre_of_mass: Table
    inertia: Table
    stiffness: Table


@dataclass
class WindioRotor:
    """Everything needed to describe the rotor."""

    name: str
    blade_count: int
    upwind: bool
    blade: WindioBlade
    aerofoils: list[Aerofoil]
    hub_radius: float
    cone_angle: float
    hub_mass: float | None = None
    hub_inertia: list[float] | None = None
    hub_location: list[float] | None = None
    gear_ratio: float = 1.0
    generator_inertia: float | None = None
    notes: list[str] = field(default_factory=list)


def _get(data: Any, path: str) -> Any:
    for key in path.split("."):
        if not isinstance(data, dict) or key not in data:
            raise WindioError(f"the file has no '{path}'")
        data = data[key]
    return data


def _maybe(data: Any, path: str) -> Any:
    try:
        return _get(data, path)
    except WindioError:
        return None


def _table(grid: Any, columns: list[Any], label: str) -> Table:
    grid = np.asarray(grid, dtype=float)
    values = [np.asarray(c, dtype=float) for c in columns]
    if any(c.shape != grid.shape for c in values):
        raise WindioError(f"{label}: grid and values have different lengths")
    if len(grid) < 2 or np.any(np.diff(grid) <= 0):
        raise WindioError(f"{label}: the grid must increase")
    if abs(grid[0]) > 1e-9 or abs(grid[-1] - 1) > 1e-9:
        raise WindioError(f"{label}: the grid must run from 0 (root) to 1 (tip)")
    if not all(np.all(np.isfinite(c)) for c in values):
        raise WindioError(f"{label}: values must be finite numbers")
    return Table(grid, values[0] if len(values) == 1 else np.stack(values, axis=-1))


def _curve(data: dict, label: str) -> Table:
    return _table(_get(data, "grid"), [_get(data, "values")], label)


def _read_axis(axis: dict) -> Table:
    parts = {k: _curve(_get(axis, k), f"reference_axis.{k}") for k in "xyz"}
    grid = np.unique(np.concatenate([t.grid for t in parts.values()]))
    points = np.stack([parts[k].at(grid) for k in "xyz"], axis=-1)
    if np.max(np.abs(points[0])) > 1e-6:
        raise WindioError("reference_axis: the first point must be the blade root, 0, 0, 0")
    points[0] = 0.0
    if np.any(np.diff(points[:, 2]) <= 0):
        raise WindioError("reference_axis.z must increase from root to tip")
    return Table(grid, points)


def _read_stiffness(data: dict) -> Table:
    terms = [_get(data, f"K{i + 1}{j + 1}") for i, j in _TERMS]
    flat = _table(_get(data, "grid"), terms, "stiffness_matrix")
    full = np.zeros((len(flat.grid), 6, 6))
    for k, (i, j) in enumerate(_TERMS):
        full[:, i, j] = full[:, j, i] = flat.values[:, k]
    if np.any(np.linalg.eigvalsh(full)[:, 0] <= 0):
        raise WindioError("stiffness_matrix must be positive definite at every station")
    return Table(flat.grid, full)


def _check_section_frame(stiffness: Table, thickness: Table) -> None:
    thin = thickness.at(stiffness.grid) < 0.5
    k = stiffness.values[thin]
    if len(k) and np.mean(k[:, 3, 3] < k[:, 4, 4]) > 0.5:
        raise WindioError(
            "K44 is smaller than K55 on the thin part of the blade. This reader takes "
            "section x towards the suction side, as the published IEA files do, which "
            "makes K44 edgewise. The file looks like x towards the trailing edge; "
            "rotate its matrices by 90 degrees first."
        )


def _blend_polar(aerofoil: dict, use: dict, reynolds: float | None,
                 notes: list[str]) -> np.ndarray:
    name = aerofoil["name"]
    sets = {p.get("configuration", "default"): p for p in _get(aerofoil, "polars")}
    tags = use.get("configuration") or [next(iter(sets))]
    weights = np.asarray(use.get("weight", [1.0] * len(tags)), dtype=float)
    if weights.ndim != 1 or not np.all((weights >= 0) & (weights <= 1)):
        raise WindioError(f"aerofoil {name}: polar weights must be between 0 and 1")
    if len(weights) != len(tags) or abs(weights.sum() - 1) > 1e-6:
        raise WindioError(f"aerofoil {name}: polar weights must match and add up to 1")
    chosen = []
    for tag in tags:
        if tag not in sets:
            raise WindioError(f"aerofoil {name} has no polar set '{tag}'")
        options = _get(sets[tag], "re_sets")
        if len(options) > 1 and reynolds is None:
            raise WindioError(
                f"aerofoil {name} has {len(options)} Reynolds numbers; say which to use")
        chosen.append(options[0] if len(options) == 1 else
                      min(options, key=lambda o: abs(o["re"] - reynolds)))
    grids = []
    for polar in chosen:
        for c in ("cl", "cd", "cm"):
            grid = np.asarray(_get(polar, f"{c}.grid"), dtype=float)
            if (grid.ndim != 1 or not grid.size or not np.isfinite(grid).all()
                    or not np.all(np.diff(grid) > 0)):
                raise WindioError(f"aerofoil {name}: {c} angles must increase strictly")
            grids.append(grid)
    angles = np.unique(np.concatenate(grids))
    angles = angles[np.insert(np.diff(angles) > 1e-9, 0, True)]
    if abs(angles[0] + 180) > 1e-6 or abs(angles[-1] - 180) > 1e-6:
        raise WindioError(f"aerofoil {name}: the polar must run from -180 to 180 degrees")
    angles[[0, -1]] = -180.0, 180.0
    columns = [sum(w * np.interp(angles, s[c]["grid"], s[c]["values"])
                   for w, s in zip(weights, chosen)) for c in ("cl", "cd", "cm")]
    polar = np.column_stack([angles, *columns])
    # -180 and 180 degrees are the same direction, so OrcaFlex needs equal values.
    gap = float(np.max(np.abs(polar[0, 1:] - polar[-1, 1:])))
    if gap > 0.01:
        raise WindioError(f"aerofoil {name}: coefficients differ at -180 and 180 degrees")
    if gap > 1e-6:
        notes.append(f"aerofoil {name}: coefficients at -180 and 180 degrees differed by "
                     f"{gap:.2g}; the mean is used at both")
    polar[[0, -1], 1:] = polar[[0, -1], 1:].mean(axis=0)
    return polar


def _read_aerofoils(data: dict, reynolds: float | None,
                    notes: list[str]) -> list[Aerofoil]:
    library = {a["name"]: a for a in _get(data, "airfoils")}
    result = []
    for use in _get(data, "components.blade.outer_shape.airfoils"):
        source = library.get(use["name"])
        if source is None:
            raise WindioError(f"the blade uses aerofoil '{use['name']}', which is not in the file")
        result.append(Aerofoil(
            name=use["name"], thickness=float(_get(source, "rthick")),
            aerodynamic_centre=float(_get(source, "aerodynamic_center")),
            polar=_blend_polar(source, use, reynolds, notes),
            spanwise_position=use.get("spanwise_position"),
        ))
    return result


def read_windio_rotor(path: str | Path, reynolds: float | None = None) -> WindioRotor:
    """Read blade, hub and aerofoil data from a windIO v2 turbine file.

    Args:
        path: The turbine YAML file.
        reynolds: Needed only when an aerofoil has polars at several Reynolds
            numbers; the closest one is used.

    Raises:
        WindioError: The file is not windIO v2, or data is missing or unusable.
    """
    loader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
    data = yaml.load(Path(path).read_text(encoding="utf-8"), Loader=loader)
    version = str(_maybe(data, "windIO_version"))
    if not version.startswith("2"):
        raise WindioError(
            f"windIO version is {version}; this reader needs version 2. "
            "windIO ships a converter from version 1.")
    outer = _get(data, "components.blade.outer_shape")
    beam = _get(data, "components.blade.structure.elastic_properties")
    inertia = _get(beam, "inertia_matrix")
    chord = _curve(_get(outer, "chord"), "chord")
    offset_x = outer.get("section_offset_x")
    grid = _get(inertia, "grid")
    blade = WindioBlade(
        reference_axis=_read_axis(_get(data, "components.blade.reference_axis")),
        chord=chord,
        twist=_curve(_get(outer, "twist"), "twist"),
        thickness=_curve(_get(outer, "rthick"), "rthick"),
        section_offset_y=_curve(_get(outer, "section_offset_y"), "section_offset_y"),
        section_offset_x=(_curve(offset_x, "section_offset_x") if offset_x else
                          Table(chord.grid, np.zeros(len(chord.grid)))),
        mass=_table(grid, [_get(inertia, "mass")], "mass"),
        centre_of_mass=_table(
            grid, [_get(inertia, "cm_x"), _get(inertia, "cm_y")], "centre of mass"),
        inertia=_table(
            grid, [_get(inertia, k) for k in ("i_edge", "i_flap", "i_cp")], "inertia"),
        stiffness=_read_stiffness(_get(beam, "stiffness_matrix")),
    )
    _check_section_frame(blade.stiffness, blade.thickness)
    hub = _get(data, "components.hub")
    body = hub.get("elastic_properties") or {}
    generator = _maybe(data, "components.drivetrain.generator.elastic_properties.inertia")
    notes = []
    if beam.get("structural_damping"):
        notes.append("structural damping ratios per mode are in the file; they are not "
                     "read, because turning them into coefficients needs the mode frequencies")
    if _maybe(beam, "point_mass.mass") is not None:
        notes.append("blade point masses are in the file and are not read")
    count = _get(data, "assembly.number_of_blades")
    orientation = _get(data, "assembly.rotor_orientation")
    if type(count) is not int or count <= 0:
        raise WindioError("number_of_blades must be a positive integer")
    # windIO v2 schema, assembly.rotor_orientation: enum of exactly these six spellings.
    if orientation not in _ORIENTATIONS:
        raise WindioError(f"rotor_orientation must be one of {', '.join(_ORIENTATIONS)}")
    diameter = _get(hub, "diameter")
    gearbox = _maybe(data, "components.drivetrain.gearbox") or {}
    ratio = gearbox.get("gear_ratio", 1.0)
    for field, value in (("diameter", diameter), ("mass", body.get("mass", 0)), ("gear_ratio", ratio)):
        if type(value) not in (int, float) or not np.isfinite(value):
            raise WindioError(f"{field} must be a finite number")
    if diameter <= 0 or body.get("mass", 0) < 0:
        raise WindioError("hub diameter must be positive and mass nonnegative")
    if not 1 <= ratio <= 1000:
        raise WindioError("gear_ratio must be in [1, 1000]")
    return WindioRotor(
        name=str(data.get("name", "Turbine")),
        blade_count=count,
        upwind=orientation.lower() == "upwind",
        blade=blade,
        aerofoils=_read_aerofoils(data, reynolds, notes),
        hub_radius=diameter / 2,
        cone_angle=float(_get(hub, "cone_angle")),
        hub_mass=body.get("mass"),
        hub_inertia=body.get("inertia"),
        hub_location=body.get("location"),
        gear_ratio=float(ratio),
        generator_inertia=float(generator[0]) if generator else None,
        notes=notes,
    )
