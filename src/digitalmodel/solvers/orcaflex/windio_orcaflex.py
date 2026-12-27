"""Turn a windIO v2 rotor into an OrcaFlex 12.0 beam-blade turbine (#4820).

The result is plain data for a ``generic`` model spec: one turbine with a typed
``beam_blade``, and the wing types it uses. Units go from windIO's N and kg to
OrcaFlex's kN and te.

How the section data is converted
    windIO gives 6x6 stiffness about the reference axis, in the chord frame.
    OrcaFlex wants principal values plus the points they act at:
    * neutral axis from the axial-bending terms, then bending stiffness moved to
      it and turned to its principal axes (structural twist);
    * shear centre from the shear-torsion terms, then torsional stiffness moved
      to it;
    * principal shear stiffnesses and their direction (shear twist);
    * inertia moved to the centre of mass and turned to its principal axes.
    Any other coupling (bend-twist, for example) has no place in the OrcaFlex
    table. It is refused unless the caller accepts losing it.

Axes. windIO and OrcaFlex both take x to the suction side and y to the trailing
edge, and a positive twist turns the leading edge upwind.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import numpy as np
import yaml

from digitalmodel.solvers.orcaflex.modular_generator.schema.beam_blade import BeamBlade
from digitalmodel.solvers.orcaflex.windio_reader import (
    Aerofoil,
    WindioBlade,
    WindioError,
    WindioRotor,
    read_windio_rotor,
)

# Pairs the OrcaFlex profile table can hold, besides the diagonal.
_HELD = {(0, 1), (0, 5), (1, 5), (2, 3), (2, 4), (3, 4)}
_ROUND_SECTION = 0.02  # below this difference a section has no clear principal axis
_MIN_GRID_STEP = 1e-3  # stations closer than this are merged


@dataclass
class Principal:
    """Principal values about x and y, and the angle of those axes (deg)."""

    x: np.ndarray
    y: np.ndarray
    angle: np.ndarray


@dataclass
class OrcaFlexRotor:
    """Spec data for the ``generic`` model."""

    turbine: dict[str, Any]
    wing_types: list[dict[str, Any]]
    notes: list[str] = field(default_factory=list)

    def as_generic(self) -> dict[str, Any]:
        """The part of a ``generic`` spec that holds this rotor."""
        return {"wing_types": self.wing_types, "turbines": [self.turbine]}


def principal_axes(tensors: np.ndarray) -> Principal:
    """Principal values of symmetric 2x2 tensors along the blade.

    The angle has the sign of OrcaFlex twist (positive turns the leading edge
    upwind), so the first axis is (cos a, -sin a) in the section frame. Angles
    are followed from the tip to the root so that they do not jump by 90 degrees
    between stations. A nearly round section keeps the angle of its neighbour.
    """
    count = len(tensors)
    result = Principal(np.zeros(count), np.zeros(count), np.zeros(count))
    previous = 0.0
    for i in reversed(range(count)):
        t = tensors[i]
        low, high = np.linalg.eigvalsh(t)
        angle = previous
        if (high - low) / high > _ROUND_SECTION:
            angle = 0.5 * np.degrees(np.arctan2(-2 * t[0, 1], t[0, 0] - t[1, 1]))
            angle += 90.0 * round((previous - angle) / 90.0)
        c, s = np.cos(np.radians(angle)), np.sin(np.radians(angle))
        first, second = np.array([c, -s]), np.array([s, c])
        result.x[i], result.y[i] = first @ t @ first, second @ t @ second
        result.angle[i] = previous = angle
    return result


def _symmetric(xx: np.ndarray, yy: np.ndarray, xy: np.ndarray) -> np.ndarray:
    return np.stack([np.stack([xx, xy], -1), np.stack([xy, yy], -1)], -2)


def dropped_couplings(stiffness: np.ndarray) -> dict[str, float]:
    """Coupling terms OrcaFlex cannot hold, as a fraction of the direct terms."""
    found = {}
    for i in range(6):
        for j in range(i + 1, 6):
            if (i, j) in _HELD:
                continue
            size = np.abs(stiffness[:, i, j]) / np.sqrt(
                stiffness[:, i, i] * stiffness[:, j, j])
            if size.max() > 1e-6:
                found[f"K{i + 1}{j + 1}"] = float(size.max())
    return found


def _stations(blade: WindioBlade) -> np.ndarray:
    """Grid of the structural tables, filled in with that of the outer shape."""
    grid = list(blade.stiffness.grid)
    for table in (blade.mass, blade.chord, blade.twist, blade.thickness,
                  blade.section_offset_x, blade.section_offset_y):
        for g in table.grid:
            if min(abs(g - k) for k in grid) > _MIN_GRID_STEP:
                grid.append(g)
    return np.array(sorted(grid))


def _section_to_axis(offset: np.ndarray, twist: np.ndarray) -> np.ndarray:
    """Rotate (x, y) offsets from the chord frame to the reference axis frame."""
    c, s = np.cos(np.radians(twist)), np.sin(np.radians(twist))
    x, y = offset[:, 0], offset[:, 1]
    return np.stack([x * c + y * s, y * c - x * s], axis=-1)


def _structure(blade: WindioBlade, grid: np.ndarray, twist: np.ndarray) -> dict[str, np.ndarray]:
    k = blade.stiffness.at(grid)
    ea = k[:, 2, 2]
    neutral = np.stack([-k[:, 2, 4] / ea, k[:, 2, 3] / ea], -1)
    bending = principal_axes(_symmetric(
        k[:, 3, 3] - k[:, 2, 3] ** 2 / ea,
        k[:, 4, 4] - k[:, 2, 4] ** 2 / ea,
        k[:, 3, 4] - k[:, 2, 3] * k[:, 2, 4] / ea))
    shear_block = k[:, :2, :2]
    arm = np.linalg.solve(shear_block, k[:, :2, 5:])[..., 0]  # (-y, x) of the centre
    shear_centre = np.stack([arm[:, 1], -arm[:, 0]], -1)
    gj = k[:, 5, 5] - np.einsum("ni,ni->n", k[:, :2, 5], arm)
    shear = principal_axes(shear_block)

    mass = blade.mass.at(grid)
    com = blade.centre_of_mass.at(grid)
    edge, flap, product = blade.inertia.at(grid).T
    about_com = _symmetric(
        edge - mass * com[:, 1] ** 2, flap - mass * com[:, 0] ** 2,
        -(product - mass * com[:, 0] * com[:, 1]))
    if np.any(np.linalg.eigvalsh(about_com)[:, 0] <= 0):
        raise WindioError("blade inertia is too small for its centre of mass offset; "
                          "it must be given about the reference axis")
    inertia = principal_axes(about_com)

    com, neutral, shear_centre = (
        _section_to_axis(p, twist) for p in (com, neutral, shear_centre))
    return {
        "mass_per_unit_length": mass / 1000,
        "radius_of_gyration_z": np.sqrt((inertia.x + inertia.y) / mass),
        "radius_of_gyration_ratio": np.sqrt(inertia.y / inertia.x),
        "com_offset_x": com[:, 0], "com_offset_y": com[:, 1],
        "inertia_twist": twist + inertia.angle,
        "ei_x": bending.x / 1000, "ei_y": bending.y / 1000,
        "ea": ea / 1000, "gj": gj / 1000,
        "kx_ga": shear.x / 1000, "ky_ga": shear.y / 1000,
        "neutral_axis_offset_x": neutral[:, 0], "neutral_axis_offset_y": neutral[:, 1],
        "shear_centre_offset_x": shear_centre[:, 0],
        "shear_centre_offset_y": shear_centre[:, 1],
        "structural_twist": twist + bending.angle,
        "shear_twist": twist + shear.angle,
    }


def _unique_aerofoils(aerofoils: list[Aerofoil]) -> list[Aerofoil]:
    """Thickest first; the same aerofoil used twice counts once."""
    by_name: dict[str, Aerofoil] = {}
    for a in aerofoils:
        first = by_name.setdefault(a.name, a)
        if not np.array_equal(first.polar, a.polar):
            raise WindioError(
                f"aerofoil {a.name} is used with different polar sets along the blade")
    ordered = sorted(by_name.values(), key=lambda a: -a.thickness)
    if any(a.thickness == b.thickness for a, b in zip(ordered, ordered[1:])):
        raise WindioError("two aerofoils have the same thickness, so they cannot be "
                          "placed on the blade by thickness")
    return ordered


def _wing_type_rows(blade: WindioBlade, aerofoils: list[Aerofoil],
                    span: np.ndarray, thickness: np.ndarray) -> list[dict[str, Any]]:
    """Put each wing type where the blade has its thickness.

    windIO says the thickness curve decides when it and the spanwise positions
    disagree. Where several stations have that thickness, the one next to the
    changing part is used.
    """
    if np.any(np.diff(thickness) > 1e-9):
        raise WindioError("relative thickness grows towards the tip somewhere; "
                          "wing types cannot be placed by thickness")
    rows = []
    for a in aerofoils:
        if a.thickness >= thickness[0]:
            rows = []  # a thicker aerofoil found earlier is never reached
            at = span[np.flatnonzero(thickness >= thickness[0] - 1e-9)[-1]]
        elif a.thickness <= thickness[-1]:
            at = span[np.flatnonzero(thickness <= thickness[-1] + 1e-9)[0]]
        else:
            at = np.interp(-a.thickness, -thickness, span)
        rows.append({"station": _number(at), "wing_type": a.name})
        if a.thickness <= thickness[-1]:
            break
    return rows


def _number(value: float) -> float:
    """Seven figures; noise around zero becomes zero."""
    value = float(value)
    return 0.0 if abs(value) < 1e-9 else float(f"{value:.7g}")


def _column(values: np.ndarray) -> list[float]:
    return [_number(v) for v in values]


def to_orcaflex(rotor: WindioRotor, name: str = "Rotor", *,
                element_count: int = 8, aero_calculations_per_element: int = 5,
                rayleigh_damping: str | None = None,
                accept_lost_coupling: bool = False) -> OrcaFlexRotor:
    """Convert a windIO rotor to an OrcaFlex 12.0 turbine.

    Position, generator control, pitch and wind are model choices, so they are
    left to the caller.

    Raises:
        WindioError: The data cannot be held in the OrcaFlex tables.
    """
    blade = rotor.blade
    notes = list(rotor.notes)
    lost = dropped_couplings(blade.stiffness.values)
    if lost:
        text = ", ".join(f"{k} ({v:.2g})" for k, v in lost.items())
        if not accept_lost_coupling:
            raise WindioError(f"OrcaFlex has no place for these couplings: {text}")
        notes.append(f"couplings left out, as a fraction of the direct terms: {text}")

    grid = _stations(blade)
    axis = blade.reference_axis
    span = axis.at(grid)[:, 2]
    twist, chord = blade.twist.at(grid), blade.chord.at(grid)
    thickness = np.minimum(blade.thickness.at(grid), 1.0)
    aerofoils = _unique_aerofoils(rotor.aerofoils)
    by_thickness = sorted(aerofoils, key=lambda a: a.thickness)
    centre = np.interp(thickness, [a.thickness for a in by_thickness],
                       [a.aerodynamic_centre for a in by_thickness])
    columns = {
        "station": span,
        "aerodynamic_twist": twist,
        "chord": chord,
        "thickness": 100 * thickness,
        "aerodynamic_centre_x": np.zeros(len(grid)),
        "aerodynamic_centre_y": 100 * centre,
        # windIO moves the chord line from the axis; OrcaFlex places the axis
        # in the aerofoil, so the sign across the chord is reversed.
        "reference_axis_offset_x": -blade.section_offset_x.at(grid),
        "reference_axis_offset_y": blade.section_offset_y.at(grid),
        **_structure(blade, grid, twist),
    }
    rows = _wing_type_rows(blade, aerofoils, span, thickness)
    beam = BeamBlade(
        element_count=element_count,
        aero_calculations_per_element=aero_calculations_per_element,
        rayleigh_damping=rayleigh_damping,
        reference_axis={k: _column(axis.values[:, i]) for i, k in enumerate("xyz")},
        profile={k: _column(v) for k, v in columns.items()},
        wing_types=rows,
    )
    properties: dict[str, Any] = {
        "GeneratorGearRatio": _number(rotor.gear_ratio),
        "HubRadius": _number(rotor.hub_radius),
        "MainShaftStiffness": "Infinity",
        "RotationSense": "Clockwise",
        "BladeCount": rotor.blade_count,
        # Positive is upwind in OrcaFlex; windIO gives the size only.
        "PreConeAngle": _number(rotor.cone_angle if rotor.upwind else -rotor.cone_angle),
    }
    if rotor.generator_inertia is not None:
        properties["GeneratorInertia"] = _number(rotor.generator_inertia / 1000)
    if rotor.hub_mass is not None:
        properties["HubMass"] = _number(rotor.hub_mass / 1000)
    if rotor.hub_inertia:
        properties["HubAxialMomentOfInertia"] = _number(rotor.hub_inertia[0] / 1000)
        properties["HubTransverseMomentOfInertia"] = _number(
            (rotor.hub_inertia[1] + rotor.hub_inertia[2]) / 2000)
    if rotor.hub_location:
        properties["HubCOM"] = _number(rotor.hub_location[0])
    used = {row["wing_type"] for row in rows}
    wing_types = [{
        "name": a.name,
        "properties": {
            "Angle, Lift, Drag, Moment": [_column(r) for r in a.polar],
            "UAEnabled": False,
        },
    } for a in aerofoils if a.name in used]
    turbine = {"name": name, "properties": properties,
               "beam_blade": beam.model_dump(exclude_none=True)}
    return OrcaFlexRotor(turbine, wing_types, notes)


def main(argv: list[str] | None = None) -> int:
    """Write the rotor part of a ``generic`` spec from a windIO file."""
    parser = argparse.ArgumentParser(description=main.__doc__)
    parser.add_argument("windio", type=Path, help="windIO v2 turbine YAML")
    parser.add_argument("output", type=Path, help="YAML file to write")
    parser.add_argument("--name", default="Rotor")
    parser.add_argument("--elements", type=int, default=8)
    parser.add_argument("--aero-per-element", type=int, default=5)
    parser.add_argument("--reynolds", type=float)
    parser.add_argument("--accept-lost-coupling", action="store_true")
    args = parser.parse_args(argv)
    try:
        result = to_orcaflex(
            read_windio_rotor(args.windio, args.reynolds), args.name,
            element_count=args.elements,
            aero_calculations_per_element=args.aero_per_element,
            accept_lost_coupling=args.accept_lost_coupling)
    except WindioError as error:
        parser.error(str(error))
    args.output.write_text(
        yaml.safe_dump(result.as_generic(), sort_keys=False, default_flow_style=None,
                       width=120), encoding="utf-8")
    for note in result.notes:
        print(f"note: {note}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
