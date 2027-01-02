"""Subsea structures for lifting: cited catalogue, hand checks and neutral cases.

The catalogue in ``data/subsea_lift_structures/`` holds structure mass and
hydrodynamic inputs for splash-zone and lowering studies, read from public
examples, one citation per row. The first rows are the lumped-buoy models of
the public OrcaFlex examples F01 (Orcina): the lowered cone (with its slam
buoy) and the trapped-water hollow pile. The F07 suction anchor is a spar
buoy, a stack of 31 cylinders, held with its ``cylinders`` list and its two
lumped child buoys (trapped water, top-cap axial added mass) in
``child_buoys``. The ``expand_cases`` hand checks omit the children. The converted
copies are held in ``docs/domains/orcaflex/examples/modular/``. ``extract_row``
reads a row back from those files (SI units, te to kg), and a test keeps each
catalogue row equal to its extraction.

Spar-buoy rows carry lumped equivalents derived from the cylinder stack:
- displaced volume: sum of pi/4 (OD^2 - ID^2) L, the cylinder walls and caps;
- centre of volume: volume-weighted along the stack axis, the cylinders
  listed top first, as in OrcaFlex (the last one listed sits at the stack
  base), so the F07 top cap is at the top;
- drag: normal area sum of OD L (the example sets
  ``NormalDragAreaCalculatedFromGeometry``), axial area sum of
  ``CylinderAxialDragArea``, each Cd area-weighted, so 0.5 rho Cd A v|v| on an
  axis equals the cylinder sum for a uniform relative velocity;
- added mass: ``None``. The reference volume OrcaFlex applies to a spar-buoy
  cylinder's added-mass coefficient is not held in the repository, so
  ``added_mass_kg`` returns ``None`` and the cases say "not established".

Hand checks (closed form, no solver):
- ``submerged_weight_n``: (M - rho V) g, fully submerged.
- ``submerged_weight_at_immersion_n``: (M - rho V(h)) g for a spar-stack row
  immersed h along a vertical axis from the end the caller names (#7305).
- ``added_mass_kg``: Ca times the local reference mass on each axis of a
  lumped buoy. An unspecified mass defaults to rho V.
- ``drag_force_n``: 0.5 rho Cd A v_i |v| on each local axis of a lumped row,
  and the cross-flow form (|v_n| on x and y, |v_z| on z) for a spar row.
- ``lumped_proportion_wet`` and ``lumped_loads_at_depth``: the OrcaFlex
  lumped-buoy proportion wet PW = h_wet / h from the depth of the centre of
  volume. PW scales buoyancy, added mass and drag. Weight in water is
  dry weight minus scaled buoyancy (#7305).
- ``assembly_totals``: mass, displaced volume, submerged weight, centre
  of mass and inertia over a parent buoy, its attached buoys and the lines
  with both ends on it (F01 Manifold block: 60 buoys and 30 framework tubes).
- ``assembly_lumped_hydrodynamics``: fully submerged added mass, Cd x drag
  area and slam area sums over the lumped parts of such an assembly, spar
  parts excluded.
- ``airy_surface_elevation`` and ``assembly_wave_kinematics``: a linear
  regular wave's surface at one instant, and its particle velocity and
  acceleration at each part's centre of wetted volume (DNV-RP-C205 Table 3-1);
  ``assembly_wave_drag`` the lumped-buoy drag of each part from that velocity
  plus a uniform current or a current profile with depth (linear between
  the given points), and ``assembly_wave_inertia`` its fluid
  acceleration load Cm M_ref a, less Ca M_ref times the assembly acceleration.
- ``assembly_drag_force_n``: 0.5 rho |v| (Cd A tensor) v for such an
  assembly, the lumped-buoy drag of the OrcaFlex theory page summed in the
  parent axes.
- ``assembly_drag_moment_nm``: sum of r x F of those part drags about a
  given point, each applied at its centre of wetted volume.

``expand_cases`` turns rows x sea states x lowering depths into
solver-neutral case specs. Nothing is run in a licensed solver.

Limits:
- Coefficients are on the structure's local axes; the trapped-water pile
  starts with attitude (0, 90, 90) deg, so its local z is horizontal.
- ``submerged_weight_n`` assumes full submergence. Partial submergence is
  computed for spar-stack rows (vertical axis, flat surface) and, by the
  OrcaFlex proportion-wet rule on the buoy height, for lumped rows; the
  trapped-water mass is not computed here.
- The cone's slam area and its constant slam force coefficients for water
  entry (5) and exit (2.5) are those of the example's attached 'Slam Buoy'
  (``LumpedBuoySlamArea``, ``LumpedBuoySlamForceDataEntry`` and ``Exit``);
  the zeros on 'Lumped Cone' itself belong to that buoy, not to the slam
  buoy. They are carried as inputs; no slam force is computed here.
- Sea states other than a row's own and lowering depths are parametric
  inputs, not site data.
- A user-specified wave-component train (F07) is carried by type, component
  count and direction only; its components stay in the source file, so a
  case built on the ``source`` sea state cannot be rerun from the case alone.
- For F07, ``expand_cases`` carries ``child_buoys`` as inputs only.
  ``assembly_lumped_hydrodynamics`` reads both children from the model and
  scales each child's added mass by its wet fraction. It excludes the spar.
"""

from __future__ import annotations

import json
import math
import os
import re
from copy import deepcopy
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Callable, Iterable

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.wave_loads.theory import G, AiryWave, apparent_period, breaking_height

DATABASE = "subsea_lift_structures"
ROOT = Path(__file__).resolve().parents[4]
DATABASE_DIR = ROOT / "data" / DATABASE

# Standard acceleration of gravity, m/s2: 980.665 cm/s2 (3rd CGPM, 1901,
# Declaration 2). The F01 general data set no gravity key, so OrcaFlex takes
# g from its SI units system. That OrcaFlex SI uses exactly this value is
# assumed: Orcina's General data help page says selecting SI fixes g but
# gives no number. At g = 9.81 the cone's submerged weight would be 0.034 %
# higher (109,812.6 N, not 109,775.15 N).
STANDARD_GRAVITY = 9.80665


class _SourceLoader(yaml.SafeLoader):
    """Safe loader that keeps YAML 1.1 base-60 (time-form) scalars as text.

    PyYAML reads an unquoted ``1:30`` as the integer 90 and ``12:30:00`` as
    45000 (YAML 1.1 sexagesimal int and float). An OrcaFlex number is never
    written so, and after parsing the time form can not be told from a
    number, so it is kept as its text here and ``digitalmodel.common.validate``
    (or ``float``) refuses it.
    """

    def construct_mapping(self, node: yaml.MappingNode, deep: bool = False) -> dict:
        """Resolve OrcaFlex's bare ~ horizontal factor before it looks like an explicit null."""
        data = super().construct_mapping(node, deep=deep)
        field = "HorizontalCurrentFactor"
        if data.get(field, 1.0) is None:
            for key, value in reversed(node.value):
                if key.value == field:
                    if value.value == "~":
                        data[field] = 1.0
                    break
        return data


def _int_or_time_text(loader: yaml.SafeLoader, node: yaml.ScalarNode) -> Any:
    if ":" in node.value:
        return str(node.value)
    return yaml.SafeLoader.construct_yaml_int(loader, node)


def _float_or_time_text(loader: yaml.SafeLoader, node: yaml.ScalarNode) -> Any:
    if ":" in node.value:
        return str(node.value)
    return yaml.SafeLoader.construct_yaml_float(loader, node)


_SourceLoader.add_constructor("tag:yaml.org,2002:int", _int_or_time_text)
_SourceLoader.add_constructor("tag:yaml.org,2002:float", _float_or_time_text)


def _include(source_dir: Path, name: str) -> Any:
    """Read one example include file; base-60 time-form scalars stay text."""
    return yaml.load((source_dir / "includes" / name).read_text(encoding="utf-8"),
                     Loader=_SourceLoader)


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    for item in items:
        if item["Name"] == name:
            return item
    raise ValueError(f"no buoy named {name!r} in the example")


def _floats(buoy: dict[str, Any], key: str, *, nonnegative: bool = False) -> list[float]:
    """Three finite buoy components, non-negative for areas, inertia and coefficients."""
    check = validate.non_negative_values if nonnegative else validate.finite_values
    values = check(key, _yaml_numbers(buoy[key]))
    if values.shape != (3,):
        raise ValueError(f"{key} must hold three values")
    return values.tolist()


# PyYAML (YAML 1.1) reads a number in exponent form without a decimal point
# or exponent sign, such as ``1e-6`` written by OrcaFlex or ``27e3``, as text.
_EXPONENT_TEXT = re.compile(r"[+-]?(\d+(\.\d*)?|\.\d+)[eE][+-]?\d+", re.ASCII)


def _yaml_number(value: Any) -> Any:
    """Return exponent-form text such as ``'1e-6'`` as a float; any other value unchanged.

    Other text stays text, so ``digitalmodel.common.validate`` still refuses it.
    """
    if isinstance(value, str) and _EXPONENT_TEXT.fullmatch(value):
        return float(value)
    return value


def _yaml_numbers(values: Any) -> Any:
    """Apply :func:`_yaml_number` to each item of a YAML list; any other value unchanged."""
    if isinstance(values, list):
        return [_yaml_number(v) for v in values]
    return values


def _sea_state(wave: dict[str, Any]) -> dict[str, Any]:
    """Read one train with a finite direction and positive periods.

    Dean height and component amplitudes are non-negative. JONSWAP Hs, Tz
    and gamma are positive. Component rows include a finite phase lag.
    """
    kind = wave["WaveType"]
    direction = validate.finite("WaveDirection", _yaml_number(wave["WaveDirection"]))
    if kind == "Dean stream":
        return {"type": "dean_stream", "direction_deg": direction,
                "height_m": validate.non_negative("WaveHeight", _yaml_number(wave["WaveHeight"])),
                "period_s": validate.positive("WavePeriod", _yaml_number(wave["WavePeriod"]))}
    if kind == "JONSWAP" and wave.get("WaveJONSWAPParameters") == "Partially specified":
        return {"type": "jonswap", "direction_deg": direction,
                "hs_m": validate.positive("WaveHs", _yaml_number(wave["WaveHs"])),
                "tz_s": validate.positive("WaveTz", _yaml_number(wave["WaveTz"])),
                "gamma": validate.positive("WaveGamma", _yaml_number(wave["WaveGamma"]))}
    if kind == "User specified components":
        rows = wave["WaveUserSpecifiedComponentPeriod, WaveUserSpecifiedComponentAmplitude, "
                    "WaveUserSpecifiedComponentPhaseLag"]
        components = validate.finite_values("wave components", [_yaml_numbers(row) for row in rows])
        if (components.ndim != 2 or not len(components) or components.shape[1] != 3
                or (components[:, 0] <= 0).any() or (components[:, 1] < 0).any()):
            raise ValueError("wave components need a positive period, non-negative amplitude and finite phase lag")
        return {"type": "user_specified_components", "component_count": len(components),
                "direction_deg": direction}
    raise ValueError(f"wave type {kind!r} is not supported")


def _water_depth(env: dict[str, Any]) -> float:
    """Water depth of a flat, level seabed, m.

    Accepted domain, each value checked with ``digitalmodel.common.validate``
    after exponent text such as ``'5e2'`` is read as a number: ``WaterDepth``
    or else ``SeabedOriginDepth`` a finite real > 0 (``validate.positive``);
    ``SeabedSlope``, when present, a finite real (``validate.finite``) equal
    to 0 on either depth branch. Python and NumPy integers and floats are accepted. Booleans, NumPy
    booleans, masked entries, NaN, infinity, None, complex, ``timedelta``,
    ``datetime``, ``np.timedelta64``, ``np.datetime64`` and other text are
    refused with ``TypeError`` or ``ValueError``; a missing depth key raises
    ``KeyError``.
    """
    # The slope is checked before the depth key is chosen, so a sloped or
    # malformed seabed is refused on the WaterDepth branch too.
    if "SeabedSlope" in env and validate.finite("SeabedSlope", _yaml_number(env["SeabedSlope"])) != 0.0:
        raise ValueError("extract_row reads level seabeds only")
    if "WaterDepth" in env:
        return validate.positive("WaterDepth", _yaml_number(env["WaterDepth"]))
    return validate.positive("SeabedOriginDepth", _yaml_number(env["SeabedOriginDepth"]))


def _coefficient_pair(name: str, values: Any) -> list[float]:
    """Two finite non-negative coefficients (normal, axial) of one spar cylinder."""
    if not isinstance(values, (list, tuple)) or len(values) != 2:
        raise ValueError(f"{name} must be a list of two values (normal, axial), got {values!r}")
    return [float(v) for v in validate.non_negative_values(name, [_yaml_number(v) for v in values])]


def _spar_fields(buoy: dict[str, Any]) -> dict[str, Any]:
    """Cylinder list and lumped equivalents of an OrcaFlex spar buoy (module docstring).

    OrcaFlex lists spar cylinders top first: the first cylinder listed is at
    the top of the stack and the last sits at ``StackBaseCentre``. The
    returned ``cylinders`` keep that source order (listed top first, as in
    OrcaFlex); the centre of volume is summed from the stack base upward,
    over the cylinders in reverse order.

    Accepted domain, each value checked with ``digitalmodel.common.validate``
    after exponent text such as ``'1e-6'`` is read as a number:
    ``StackBaseCentre`` three finite reals with x = y = 0
    (``validate.finite_values``); ``Cylinders`` a non-empty list of mappings,
    each with ``CylinderOuterDiameter`` and ``CylinderLength`` finite and > 0
    (``validate.positive``), ``CylinderInnerDiameter`` in [0, OD]
    (``validate.in_range``), ``CylinderAxialDragArea``,
    ``CylinderSlamForceDataEntry`` and ``CylinderSlamForceDataExit`` finite
    and >= 0 (``validate.non_negative``), and ``DragForceCoefficient`` and
    ``AddedMassForceCoefficient`` two finite values >= 0
    (``validate.non_negative_values``); the total displaced volume must be
    > 0. Python and NumPy integers and floats are accepted. Booleans, NumPy
    booleans, masked entries, NaN, infinity, None, complex, ``timedelta``,
    ``datetime``, ``np.timedelta64``, ``np.datetime64`` and other text are
    refused with ``TypeError`` or ``ValueError`` naming the cylinder (number
    from 1, as listed) and field. When the total axial drag area is 0 the
    axial Cd is returned as 0 (no axial drag).
    """
    if buoy.get("NormalDragAreaCalculatedFromGeometry") not in (True, "Yes"):
        raise ValueError("extract_row reads spar buoys with normal drag area from geometry only")
    base = buoy.get("StackBaseCentre")
    if not isinstance(base, (list, tuple)) or len(base) != 3:
        raise ValueError(f"StackBaseCentre must be three values, got {base!r}")
    base_x, base_y, base_z = (float(v) for v in validate.finite_values(
        "StackBaseCentre", [_yaml_number(v) for v in base]))
    if base_x != 0.0 or base_y != 0.0:
        raise ValueError("extract_row reads spar buoys with the stack on the local z axis only")
    listed = buoy.get("Cylinders")
    if not isinstance(listed, (list, tuple)) or not listed:
        raise ValueError(f"a spar buoy needs a non-empty Cylinders list, got {listed!r}")
    cylinders = []
    for number, cyl in enumerate(listed, start=1):
        label = f"cylinder {number}"
        if not isinstance(cyl, dict):
            raise TypeError(f"{label} must be a mapping, got {cyl!r}")
        od = validate.positive(f"{label} CylinderOuterDiameter", _yaml_number(cyl["CylinderOuterDiameter"]))
        inner = validate.in_range(f"{label} CylinderInnerDiameter",
                                  _yaml_number(cyl["CylinderInnerDiameter"]), 0.0, od)
        length = validate.positive(f"{label} CylinderLength", _yaml_number(cyl["CylinderLength"]))
        axial = validate.non_negative(f"{label} CylinderAxialDragArea", _yaml_number(cyl["CylinderAxialDragArea"]))
        cylinders.append({"outer_diameter_m": od, "inner_diameter_m": inner, "length_m": length,
                          "axial_drag_area_m2": axial,
                          "drag_coefficient": _coefficient_pair(f"{label} DragForceCoefficient",
                                                                cyl["DragForceCoefficient"]),
                          "added_mass_coefficient": _coefficient_pair(
                              f"{label} AddedMassForceCoefficient", cyl["AddedMassForceCoefficient"]),
                          **{f"slam_coefficient_{end}": validate.non_negative(
                              f"{label} CylinderSlamForceData{end.title()}",
                              _yaml_number(cyl[f"CylinderSlamForceData{end.title()}"]))
                             for end in ("entry", "exit")}})
    volume = moment = normal_area = axial_area = normal_cd_area = axial_cd_area = 0.0
    for cyl in cylinders:
        od, length, cd = cyl["outer_diameter_m"], cyl["length_m"], cyl["drag_coefficient"]
        volume += math.pi / 4.0 * (od**2 - cyl["inner_diameter_m"]**2) * length
        normal_area += od * length
        normal_cd_area += cd[0] * od * length
        axial_area += cyl["axial_drag_area_m2"]
        axial_cd_area += cd[1] * cyl["axial_drag_area_m2"]
    # Listed top first: walk the stack from its base, the last cylinder listed.
    z = base_z
    for cyl in reversed(cylinders):
        od, inner, length = cyl["outer_diameter_m"], cyl["inner_diameter_m"], cyl["length_m"]
        moment += math.pi / 4.0 * (od**2 - inner**2) * length * (z + length / 2.0)
        z += length
    if volume <= 0.0:
        raise ValueError("a spar buoy's displaced volume must be positive (every cylinder has ID = OD)")
    normal_cd = normal_cd_area / normal_area
    return {
        "displaced_volume_m3": volume,
        "height_m": z - base_z,
        "centre_of_volume_m": [0.0, 0.0, moment / volume],
        "drag_area_m2": [normal_area, normal_area, axial_area],
        "drag_coefficient": [normal_cd, normal_cd,
                             axial_cd_area / axial_area if axial_area > 0.0 else 0.0],
        "added_mass_coefficient": None,
        "cylinders": cylinders,
    }


def extract_row(source_dir: str | Path, buoy_name: str,
                slam_buoy_name: str | None = None) -> dict[str, Any]:
    """Read the catalogue fields of one example lumped or spar buoy, in SI units.

    ``slam_buoy_name`` names a child buoy that carries the slam area and the
    constant entry and exit slam force coefficients, as in the F01 lowered
    cone; without it the three are ``None``. Accepted domain of the slam
    inputs, each checked with ``digitalmodel.common.validate.non_negative``:
    a finite real number at least zero (exponent text such as ``'1e-6'`` is
    read as a number). Booleans, NaN, None, complex, time values and other
    text (a variable-data table name, or an unquoted base-60 time such as
    ``1:30``, which YAML 1.1 would read as 90) are refused with ``TypeError``
    or ``ValueError``. An unknown buoy name raises ``ValueError``. A spar buoy
    adds its ``cylinders`` and the lumped equivalents of the module docstring.
    The lumped buoys connected to the structure, other than the slam buoy,
    are returned in ``child_buoys`` (F07: trapped water, top-cap axial added
    mass), te converted to kg; the key is absent when there are none.

    The source directory must contain a flat-seabed SI model with one
    supported wave train. Water density and buoy height must be positive.
    Mass, volume, inertias, drag areas, drag and added mass coefficients
    must be non-negative. All numeric fields read are finite real values.
    Positions, attitudes, inertias and diagonal coefficients have three axes.
    Optional HydrodynamicMass has three non-negative finite values in tonnes.
    Each default (~) uses displaced mass, as does an omitted vector.

    See ``_uniform_current`` for the uniform interpolated current fields and units.
    """
    source_dir = Path(source_dir)
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("extract_row reads SI examples only")
    env = _include(source_dir, "03_environment.yml")["Environment"]
    if env.get("SeabedType") != "Flat":
        raise ValueError("extract_row reads flat seabeds only")
    buoys = _include(source_dir, "08_buoys.yml")["6DBuoys"]
    buoy = _named(buoys, buoy_name)
    if buoy["BuoyType"] == "Spar buoy":
        shape = _spar_fields(buoy)
    elif buoy["BuoyType"] == "Lumped buoy" and buoy["LumpedBuoyAddedMassMethod"] == "Diagonal values":
        shape = {"displaced_volume_m3": validate.non_negative("Volume", _yaml_number(buoy["Volume"])),
                 "height_m": validate.positive("Height", _yaml_number(buoy["Height"])),
                 "centre_of_volume_m": _floats(buoy, "CentreOfVolume"),
                 "drag_area_m2": _floats(buoy, "DragArea", nonnegative=True),
                 "drag_coefficient": _floats(buoy, "DragForceCoefficient", nonnegative=True),
                 "added_mass_coefficient": _floats(buoy, "AddedMassCoefficient", nonnegative=True)}
    else:
        raise ValueError("extract_row reads spar buoys and lumped buoys with diagonal added mass only")
    slam_area = slam_entry = slam_exit = None
    if slam_buoy_name is not None:
        slam = _named(buoys, slam_buoy_name)
        if slam["Connection"] != buoy_name:
            raise ValueError("slam buoy must be attached to the structure buoy")
        slam_area, slam_entry, slam_exit = (
            validate.non_negative(f"{slam_buoy_name} {key}", _yaml_number(slam[key]))
            for key in ("LumpedBuoySlamArea", "LumpedBuoySlamForceDataEntry",
                        "LumpedBuoySlamForceDataExit"))
    if len(env["WaveTrains"]) != 1:
        raise ValueError("extract_row reads one wave train only")
    row = {
        "water_depth_m": _water_depth(env),
        "mass_kg": validate.non_negative("Mass", _yaml_number(buoy["Mass"])) * 1000.0,
        "displaced_volume_m3": shape["displaced_volume_m3"],
        "height_m": shape["height_m"],
        "centre_of_mass_m": _floats(buoy, "CentreOfMass"),
        "centre_of_volume_m": shape["centre_of_volume_m"],
        "moments_of_inertia_kg_m2": [v * 1000.0 for v in _floats(buoy, "MomentsOfInertia", nonnegative=True)],
        "initial_attitude_deg": _floats(buoy, "InitialAttitude"),
        "drag_area_m2": shape["drag_area_m2"],
        "drag_coefficient": shape["drag_coefficient"],
        "added_mass_coefficient": shape["added_mass_coefficient"],
        "slam_area_m2": slam_area,
        "slam_coefficient_entry": slam_entry,
        "slam_coefficient_exit": slam_exit,
        "source_environment": {
            "water_density_kg_m3": validate.positive("Density", _yaml_number(env["Density"])) * 1000.0,
            "sea_state": _sea_state(env["WaveTrains"][0]),
            "current": _uniform_current(env),
        },
    }
    if "cylinders" in shape:
        row["cylinders"] = shape["cylinders"]
    else:
        masses = _hydro_axes(buoy, "HydrodynamicMass", default=None, nonnegative=True)
        if any(m is not None for m in masses):
            row["hydrodynamic_mass_kg"] = [None if m is None else m * 1000.0 for m in masses]
    children = [_child_buoy(b, _rho(row)) for b in buoys
                if b["Connection"] == buoy_name and b["Name"] != slam_buoy_name]
    if children:
        row["child_buoys"] = children
    return row


def _uniform_current(env: dict[str, Any]) -> dict[str, Any]:
    """Extract a uniform current using Orcina's variation scheme for interpolated profiles.

    The environment needs one or more finite (depth in m, factor, rotation
    in degrees) rows with unit factors and a common rotation. Reference speed
    in m/s must be nonnegative. Reference direction in degrees and horizontal
    factor may have either sign. A missing factor or the OrcaFlex YAML default
    ``~`` means 1. Explicit nulls are invalid. All numbers must be finite reals,
    including NumPy integers and floats or YAML exponent text such as ``-5e-1``.

    The speed is the finite magnitude of reference speed times horizontal
    factor. Add the profile rotation to the reference direction. A negative
    horizontal factor turns the result another 180 degrees. Changed headings
    wrap into [0, 360). Either sign of zero gives zero speed without reversal.
    """
    points = env["CurrentDepth, CurrentFactor, CurrentRotation"]
    if isinstance(points, (list, tuple)):
        points = [_yaml_numbers(point) for point in points]
    profile = validate.finite_values("current profile", points)
    if profile.ndim != 2 or not len(profile) or profile.shape[1] != 3:
        raise ValueError("each current profile needs one or more depth, factor, rotation rows")
    rotation = profile[0, 2].item()
    if (env.get("VerticalCurrentVariationMethod") != "Interpolated"
            or (profile[:, 1] != 1.0).any() or (profile[:, 2] != rotation).any()):
        raise ValueError("extract_row reads uniform current profiles only")

    speed = validate.non_negative("RefCurrentSpeed", _yaml_number(env["RefCurrentSpeed"]))
    direction = validate.finite("RefCurrentDirection", _yaml_number(env["RefCurrentDirection"]))
    factor = validate.finite("HorizontalCurrentFactor",
                             _yaml_number(env.get("HorizontalCurrentFactor", 1.0)))
    magnitude = validate.finite("scaled current speed", abs(factor * speed))
    if rotation or factor < 0.0:
        reversal = 180.0 if factor < 0.0 else 0.0
        direction = (direction % 360.0 + rotation % 360.0 + reversal) % 360.0
    return {"profile": "uniform", "speed_m_s": magnitude, "direction_deg": direction}


def _child_buoy(buoy: dict[str, Any], rho: float) -> dict[str, Any]:
    """A lumped child buoy on the structure (F07: trapped water, top-cap added mass).

    The fields are the example's own inputs, te converted to kg: position on
    the parent, height, mass, volume, diagonal hydrodynamic mass, added mass
    and fluid acceleration force coefficients, drag and slam area. How
    OrcaFlex scales them with the child's immersion is not restated here.
    Density and height are positive. Mass, volume, areas, drag and added mass
    are non-negative. Vectors have three finite components. Only hydrodynamic
    mass and fluid acceleration coefficients allow per-axis YAML defaults.
    """
    if buoy["BuoyType"] != "Lumped buoy" or buoy["LumpedBuoyAddedMassMethod"] != "Diagonal values":
        raise ValueError("extract_row reads lumped child buoys with diagonal added mass only")
    rho = validate.positive("rho", rho)
    masses = _hydro_axes(buoy, "HydrodynamicMass", default=None, nonnegative=True)
    ca = _floats(buoy, "AddedMassCoefficient", nonnegative=True)
    cm = _hydro_axes(buoy, "FluidAccelerationForceCoefficient", default=None)
    volume = validate.non_negative("Volume", _yaml_number(buoy["Volume"]))
    return {
        "name": buoy["Name"],
        "position_on_parent_m": _floats(buoy, "InitialPosition"),
        "height_m": validate.positive("Height", _yaml_number(buoy["Height"])),
        "mass_kg": validate.non_negative("Mass", _yaml_number(buoy["Mass"])) * 1000.0,
        "volume_m3": volume,
        "hydrodynamic_mass_kg": [rho * volume if v is None else v * 1000.0 for v in masses],
        "added_mass_coefficient": ca,
        "fluid_acceleration_force_coefficient": [
            1.0 + c if v is None else v for c, v in zip(ca, cm)
        ],
        "drag_area_m2": _floats(buoy, "DragArea", nonnegative=True),
        "drag_coefficient": _floats(buoy, "DragForceCoefficient", nonnegative=True),
        "slam_area_m2": validate.non_negative("LumpedBuoySlamArea", _yaml_number(buoy["LumpedBuoySlamArea"])),
    }


def _component_volume_m3(buoy: dict[str, Any]) -> float:
    name = buoy["Name"]
    if buoy["BuoyType"] == "Lumped buoy":
        return validate.non_negative(f"{name} Volume", _yaml_number(buoy["Volume"]))
    if buoy["BuoyType"] == "Spar buoy":
        total = 0.0
        for number, c in enumerate(buoy["Cylinders"], start=1):
            label = f"{name} cylinder {number}"
            outer = validate.positive(f"{label} outer diameter",
                                      _yaml_number(c["CylinderOuterDiameter"]))
            inner = validate.in_range(f"{label} inner diameter",
                                      _yaml_number(c["CylinderInnerDiameter"]), 0.0, outer)
            length = validate.non_negative(f"{label} length", _yaml_number(c["CylinderLength"]))
            total += math.pi / 4.0 * (outer**2 - inner**2) * length
        return total
    raise ValueError(f"buoy type {buoy['BuoyType']!r} is not supported")


_LINE_END_COLUMNS = ("Connection", "ConnectionX", "ConnectionY", "ConnectionZ")


def _line_ends(line: dict[str, Any]) -> list[dict[str, Any]]:
    """Each end of a line as a dict keyed by OrcaFlex column name (#7665 read).

    OrcaFlex writes the end table under a key listing its columns, which
    varies between examples, for example ``Connection, ConnectionX,
    ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination,
    ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo`` (F01) or
    ``Connection, ConnectionX, ConnectionY, ConnectionZ,
    ConnectionzRelativeTo`` (L04). The key is the one whose first column is
    ``Connection``; the columns are read by name. A row may leave out
    trailing columns (F07 ``Crane wire`` gives 8 of 9), never the first four.
    """
    name = line.get("Name")
    unreadable = f"line {name!r}: end connections are not readable"
    keys = [k for k in line if isinstance(k, str) and k.split(", ")[0] == "Connection"]
    if len(keys) != 1:
        raise ValueError(f"{unreadable}: expected one end table keyed 'Connection, ...', "
                         f"found {keys}")
    columns = keys[0].split(", ")
    missing = [c for c in _LINE_END_COLUMNS if c not in columns]
    if missing:
        raise ValueError(f"{unreadable}: end table has no {missing} column")
    rows = line[keys[0]]
    if not isinstance(rows, list) or len(rows) != 2:
        raise ValueError(f"{unreadable}: expected two end rows, got {rows!r}")
    ends = []
    for row in rows:
        if (not isinstance(row, list) or not len(_LINE_END_COLUMNS) <= len(row) <= len(columns)
                or not isinstance(row[0], str)):
            raise ValueError(f"{unreadable}: end row {row!r} does not match columns {columns}")
        if not row[0].strip():
            # A blank name matches no object, so the line would be skipped
            # and its mass silently left out (PR 8380 after-merge read, point 1).
            raise ValueError(f"{unreadable}: end row {row!r} has a blank Connection name")
        ends.append(dict(zip(columns, row)))  # trailing columns left out are absent
    return ends


# A frame line's unstretched length may differ from its end-to-end distance by
# this fraction (F01: 3.041 m given for a 3.041381 m chord, 1.25e-4).
_STRAIGHT_LINE_TOLERANCE = 1e-3
# The boundary is inclusive. Binary floating point cannot hold it exactly
# (3.003 - 3.0 gives 0.0030000000000001137 against a limit of 0.003), so the
# limit is widened by this fraction of the span, 3e-12 m on a 3 m line, to
# keep a line on the boundary in (PR 8310 after-merge read, point 1).
_STRAIGHT_LINE_ROUNDOFF = 1e-12


class _LineNotRead(Exception):
    """A line on the parent that :func:`_pipe_line` does not model; the text says why."""


def _line_value(table: dict[str, Any], key: str, where: str) -> Any:
    """``table[key]``, or ``_LineNotRead`` naming ``where`` and the missing key."""
    if key not in table:
        raise _LineNotRead(f"{where} has no {key}")
    return table[key]


def _pipe_line(line: dict[str, Any], name: str, ends: list[dict[str, Any]],
               line_types: dict[str, dict[str, Any]]) -> dict[str, Any]:
    """One line with both ends on the parent, read as a straight homogeneous pipe.

    Raises ``_LineNotRead`` for a feature it does not model or a value it
    needs that is missing (for example a section set by
    ``TargetSegmentLength`` instead of ``NumberOfSegments``, no
    ``ContentsDensity``, or an unknown line type), and ``TypeError``
    or ``ValueError`` (``digitalmodel.common.validate``) for a value outside
    the domain of :func:`assembly_totals`.

    Accepted domain, each value checked with ``digitalmodel.common.validate``
    (booleans, NumPy booleans, masked entries, NaN, None, timedelta, datetime,
    complex values and other text refused): end positions finite reals;
    ``ContentsDensity`` non-negative; ``OD`` positive; ``ID`` in [0, OD);
    ``MaterialDensity`` positive; coating and lining thickness non-negative;
    each section ``Length`` positive and ``NumberOfSegments`` a positive whole
    number. A line is read as straight when its length L and end distance
    S > 0 satisfy |L - S| <= 0.1 % of S, boundary included.
    """
    if any(end.get("ConnectionzRelativeTo") is not None for end in ends):
        raise _LineNotRead("z relative to another object")
    if line.get("ContentsMethod", "Uniform") != "Uniform":
        raise _LineNotRead("contents not uniform")
    if any(key.startswith("Attachment") and line[key] for key in line):
        raise _LineNotRead("attachments")
    if "Sections" not in line:
        raise _LineNotRead("no sections with NumberOfSegments")
    end_a, end_b = (validate.finite_values(
        f"line {name!r} end {side} position",
        [_yaml_number(end[c]) for c in _LINE_END_COLUMNS[1:]]).reshape(3).tolist()
        for side, end in zip("AB", ends))
    contents_density = validate.non_negative(f"line {name!r} ContentsDensity",
                                             _yaml_number(_line_value(line, "ContentsDensity", "line"))) * 1000.0
    span = math.dist(end_a, end_b)
    sections = []
    for number, section in enumerate(line["Sections"], start=1):
        label = f"line {name!r} section {number}"
        type_name = _line_value(section, "LineType", f"section {number}")
        if type_name not in line_types:
            raise _LineNotRead(f"section {number} line type {type_name!r} is not in the line types")
        kind = line_types[type_name]
        if kind.get("Category") != "Homogeneous pipe":
            raise _LineNotRead(f"section {number} is not a homogeneous pipe")
        for layer in ("CoatingThickness", "LiningThickness"):
            if validate.non_negative(f"{label} {layer}",
                                     _yaml_number(kind.get(layer, 0.0))) != 0.0:
                raise _LineNotRead(f"section {number} is coated or lined")
        outer = validate.positive(f"{label} OD", _yaml_number(_line_value(kind, "OD", f"line type {type_name!r}")))
        inner = validate.in_range(f"{label} ID", _yaml_number(_line_value(kind, "ID", f"line type {type_name!r}")), 0.0, outer,
                                  high_inclusive=False)
        density = validate.positive(f"{label} MaterialDensity",
                                    _yaml_number(
                                        _line_value(kind, "MaterialDensity", f"line type {type_name!r}"))) * 1000.0
        length = validate.positive(f"{label} Length", _yaml_number(
                                        _line_value(section, "Length", f"section {number}")))
        segments = validate.positive(f"{label} NumberOfSegments",
                                     _yaml_number(
                                         _line_value(section, "NumberOfSegments", f"section {number}")))
        if segments != int(segments):
            raise ValueError(f"{label}: NumberOfSegments must be a whole number, got {segments!r}")
        wall = math.pi / 4.0 * (outer**2 - inner**2)
        sections.append({"line_type": type_name, "length": length,
                         "segments": int(segments), "wall_m2": wall,
                         "steel_kg_m": density * wall,
                         "contents_kg_m": contents_density * math.pi / 4.0 * inner**2,
                         "outer_m2": math.pi / 4.0 * outer**2})
    length = sum(s["length"] for s in sections)
    if span == 0.0 or (abs(length - span)
                       > (_STRAIGHT_LINE_TOLERANCE + _STRAIGHT_LINE_ROUNDOFF) * span):
        raise _LineNotRead(f"not straight: length {length} m, end distance {span} m")
    direction = [(b - a) / span for a, b in zip(end_a, end_b)]
    scale = span / length
    nodes: list[list[float]] = [[0.0, 0.0]]  # per node: arc length, mass
    for s in sections:
        step = s["length"] / s["segments"]
        half = (s["steel_kg_m"] + s["contents_kg_m"]) * step / 2.0
        for _ in range(s["segments"]):
            nodes[-1][1] += half
            nodes.append([nodes[-1][0] + step, half])
    node_points = [([a + d * arc * scale for a, d in zip(end_a, direction)], m)
                   for arc, m in nodes]
    steel_mass = sum(s["steel_kg_m"] * s["length"] for s in sections)
    contents_mass = sum(s["contents_kg_m"] * s["length"] for s in sections)
    mass = steel_mass + contents_mass
    centre = [sum(m * p[axis] for p, m in node_points) / mass for axis in range(3)]
    inertia = [[0.0] * 3 for _ in range(3)]
    for p, m in node_points:
        d = [x - x0 for x, x0 in zip(p, centre)]
        d2 = sum(v * v for v in d)
        for i in range(3):
            for j in range(3):
                inertia[i][j] += m * ((d2 if i == j else 0.0) - d[i] * d[j])
    return {"name": name, "line_types": sorted({s["line_type"] for s in sections}),
            "length_m": length,
            "steel_volume_m3": sum(s["wall_m2"] * s["length"] for s in sections),
            "steel_mass_kg": steel_mass, "contents_mass_kg": contents_mass,
            "mass_kg": mass,
            "displaced_volume_m3": sum(s["outer_m2"] * s["length"] for s in sections),
            "centre_of_mass_m": centre,
            "inertia_about_own_centre_kg_m2": inertia}


def _line_types(source_dir: Path) -> dict[str, dict[str, Any]]:
    """The line types of ``05_line_types.yml`` keyed by name (PR 8310 after-merge read, point 2).

    No file, an empty file, no ``LineTypes`` key or ``LineTypes: ~`` give no
    line types, so each parent line is named, not summed, with the reason
    used for one absent line type. A table that is present but not a list
    of mappings each with a text ``Name`` raises ``ValueError``.
    """
    if not (source_dir / "includes" / "05_line_types.yml").is_file():
        return {}
    data = _include(source_dir, "05_line_types.yml")
    if data is None:
        return {}
    if not isinstance(data, dict):
        raise ValueError(f"05_line_types.yml: line types are not readable, got {data!r}")
    table = data.get("LineTypes")
    if table is None:
        return {}
    if not isinstance(table, list) or not all(
            isinstance(t, dict) and isinstance(t.get("Name"), str) for t in table):
        raise ValueError("05_line_types.yml: line types must be a list of mappings, "
                         f"each with a text Name, got {table!r}")
    return {t["Name"]: t for t in table}


def _line_table(data: Any) -> list[Any]:
    """The ``Lines`` list of a loaded ``07_lines.yml`` (PR 8380 after-merge read, point 2).

    An empty file, an absent ``Lines`` key and ``Lines:`` with no entries (null
    or ``[]``) mean no lines. Any other value that is not a list, such as
    ``Lines: false`` or ``Lines: 0``, raises ``ValueError``, rather than being
    read as no lines and leaving the lines' mass out.
    """
    if data is None:
        return []
    if not isinstance(data, dict):
        raise ValueError(f"07_lines.yml must hold a mapping with a Lines list, got {data!r}")
    lines = data.get("Lines")
    if lines is None:
        return []
    if not isinstance(lines, list):
        raise ValueError(f"07_lines.yml: Lines must be a list of lines, got {lines!r}")
    return lines


def _parent_lines(source_dir: Path, parent_name: str,
                  child_names: set[str]) -> tuple[list[dict[str, Any]], list[tuple[str, str]]]:
    """Lines with both ends on the parent buoy, as straight homogeneous pipes (#7665 read).

    Each section's mass per unit length is the pipe wall, rho_s pi/4
    (OD^2 - ID^2), plus the contents, rho_c pi/4 ID^2; its displaced volume
    per unit length is pi/4 OD^2 (``docs/domains/orcaflex/reference/
    line-types-geometry-mass.md``: the outer and inner diameters give the
    buoyancy and the contents mass, the homogeneous-pipe mass comes from the
    material density). Each segment's mass goes half to the node at each of
    its ends (Orcina, "Line theory: Overview": "Each line segment is divided
    into two halves and the properties (mass, weight, buoyancy, drag etc.) of
    each half-segment are lumped and assigned to the node at that end of the
    segment"). The nodes lie on the straight line from end A to end B.
    Returns the lines read and, as (name, reason) pairs, the lines on the
    assembly that are not summed (#7675: named, not summed): a line with an
    end on the parent or a child and the other end elsewhere or on a child,
    whose weight is shared with another object, and a line with both ends on
    the parent that is not a straight, uniformly filled, uncoated
    homogeneous pipe without attachments or z relative to another object.
    A value outside the domain of :func:`assembly_totals` raises
    ``TypeError`` or ``ValueError``.
    """
    path = source_dir / "includes" / "07_lines.yml"
    if not path.is_file():
        return [], []
    lines = _line_table(_include(source_dir, "07_lines.yml"))
    held: list[dict[str, Any]] = []
    not_summed: list[tuple[str, str]] = []
    line_types: dict[str, dict[str, Any]] | None = None
    for line in lines:
        name = line["Name"]
        ends = _line_ends(line)
        owners = [end["Connection"] for end in ends]
        if not any(o == parent_name or o in child_names for o in owners):
            continue
        if not all(o == parent_name for o in owners):
            not_summed.append((str(name), "an end elsewhere or on a child"))
            continue
        if line_types is None:
            line_types = _line_types(source_dir)
        try:
            held.append(_pipe_line(line, name, ends, line_types))
        except _LineNotRead as gap:
            not_summed.append((str(name), str(gap)))
    return held, not_summed


def _checked_buoy(b: dict[str, Any], is_parent: bool) -> dict[str, Any]:
    """The numeric inputs of one assembly buoy, each checked with ``validate``."""
    name = b["Name"]
    checked = {
        "mass_te": validate.non_negative(f"{name} Mass", _yaml_number(b["Mass"])),
        "centre_of_mass_m": validate.finite_values(f"{name} CentreOfMass", _yaml_numbers(b["CentreOfMass"])),
        "moments_of_inertia_te_m2": validate.non_negative_values(
            f"{name} MomentsOfInertia", _yaml_numbers(b["MomentsOfInertia"])),
    }
    if not is_parent:
        checked["position_m"] = validate.finite_values(f"{name} InitialPosition", _yaml_numbers(b["InitialPosition"]))
        checked["attitude_deg"] = validate.finite_values(f"{name} InitialAttitude", _yaml_numbers(b["InitialAttitude"]))
    for key, values in checked.items():
        if key != "mass_te" and values.shape != (3,):
            raise ValueError(f"{name} {key} must hold 3 values, got {values.tolist()!r}")
    if b["BuoyType"] == "Lumped buoy":
        validate.non_negative(f"{name} Volume", _yaml_number(b["Volume"]))
    elif b["BuoyType"] == "Spar buoy":
        if not isinstance(b["Cylinders"], list) or not b["Cylinders"]:
            raise ValueError(f"{name} Cylinders must be a non-empty list")
        for c in b["Cylinders"]:
            od, inner, _ = (validate.non_negative(f"{name} {key}", _yaml_number(c[key])) for key in (
                "CylinderOuterDiameter", "CylinderInnerDiameter", "CylinderLength"))
            if inner > od:
                raise ValueError(f"{name} cylinder inner diameter {inner!r} exceeds outer diameter {od!r}")
    return {k: (v if k == "mass_te" else [float(x) for x in v]) for k, v in checked.items()}


def assembly_totals(source_dir: str | Path, parent_name: str) -> dict[str, Any]:
    """Sum mass and displaced volume over a parent buoy, its attached buoys and its lines (#7305).

    For a multi-buoy example such as F01 Manifold block: a parent buoy with
    lumped and spar child buoys connected to it, and lines with both ends on
    the parent (F01: the 30 framework tubes, Frame 1 to Frame 30). Mass is
    the sum of each buoy's ``Mass`` (te to kg) and each line's pipe wall and
    contents mass. Displaced volume is the lumped ``Volume`` or, for a spar
    buoy, sum of pi/4 (OD^2 - ID^2) L over its cylinders, and pi/4 OD^2 L
    for a line (see :func:`_parent_lines`). The submerged weight is
    (M - rho V) g with the example's water density and standard gravity,
    fully submerged. Only one level of children is read; a child of a child
    raises ``ValueError``. ``buoy_totals`` and ``line_totals`` split the
    three sums; ``lines`` gives each line.

    The centre of mass (``centre_of_mass_m``, parent buoy axes) is the
    mass-weighted mean of each part's centre of mass. A child's centre of
    mass in the parent axes is its ``InitialPosition`` plus its local
    ``CentreOfMass`` turned by its ``InitialAttitude``: right-hand turns of
    rotation 1 about Bx, rotation 2 about the new By and rotation 3 about the
    new Bz (``docs/domains/orcaflex/reference/6d-buoys-common-data.md``,
    "Initial position and attitude"). A line's mass sits at its nodes.

    The inertia (``inertia_kg_m2``, 3 x 3, kg.m2) is about the assembly
    centre of mass in the parent buoy axes. Each part's ``MomentsOfInertia``
    are the diagonal terms about its own centre of mass along its own axes,
    off-diagonal terms zero (``docs/domains/orcaflex/reference/
    6d-buoys-common-data.md``, "Moments of inertia"). The part tensor is
    turned into the parent axes, R I R^T, and shifted by the parallel-axis
    term m (|d|^2 E - d d^T), with d the part centre of mass less the
    assembly centre of mass. A line adds its node masses as points.

    Accepted input domain (each value checked with
    ``digitalmodel.common.validate``; booleans, NumPy booleans, masked
    entries, NaN, infinities, None, time values, complex values and text
    are refused with ``TypeError`` or ``ValueError``). The one text form
    read as a number is an exponent such as ``1e-6`` or ``14.84375e3``,
    which PyYAML loads as text (F07 Suction anchor, F01 Trapped water):

    - ``source_dir``: a ``str`` or path-like naming an SI example folder;
      ``parent_name``: a non-empty ``str``, the name of one 6D buoy;
    - buoy ``Mass`` and lumped ``Volume``: finite, >= 0; the total mass > 0;
    - spar cylinder OD > 0, 0 <= ID <= OD, length >= 0;
    - ``CentreOfMass``, ``InitialPosition``, ``InitialAttitude``: 3 finite
      numbers; ``MomentsOfInertia``: 3 finite numbers >= 0;
    - water ``Density`` > 0;
    - parent lines: end positions 3 finite numbers; ``ContentsDensity`` >= 0;
      homogeneous pipe OD > 0, 0 <= ID < OD, MaterialDensity > 0, no
      coating or lining; section length > 0, ``NumberOfSegments`` a whole
      number >= 1. A parent line is read as straight when its total length
      is within 0.1 % of its end distance; otherwise it is named, not summed.

    Buoy names must be unique. A line's end table is read by column name,
    whichever OrcaFlex column set it uses (see :func:`_line_ends`); an
    unreadable table raises ``ValueError``. Each line end and buoy
    ``Connection`` must be a non-blank ``str``; an empty or whitespace-only
    name raises ``ValueError``. ``Lines`` in ``07_lines.yml`` must be a list;
    an absent file, an empty file, an absent key, null or ``[]`` mean no
    lines, and any other value (``false``, ``0``, a mapping) raises
    ``ValueError``. Lines that touch neither the
    parent nor a child are skipped. A line with an end on the parent or a
    child and the other end elsewhere or on a child (a mooring, a crane
    wire) is not summed: it is named in ``lines_not_summed`` and put first
    in ``not_established`` with the reason (#7675). So is a line with both
    ends on the parent that is not read as a straight homogeneous pipe
    (see :func:`_parent_lines`); the totals then leave it out.

    Drag and added mass are not combined here: the OrcaFlex immersion
    scaling of lumped child buoys would be needed. They are listed in
    ``not_established``. :func:`assembly_lumped_hydrodynamics` gives the fully
    submerged sums over the lumped parts.
    """
    if isinstance(source_dir, bool) or not isinstance(source_dir, (str, os.PathLike)):
        raise TypeError(f"source_dir must be a str or path, got {source_dir!r}")
    if not isinstance(parent_name, str) or not parent_name:
        raise TypeError(f"parent_name must be a non-empty str, got {parent_name!r}")
    source_dir = Path(source_dir)
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("assembly_totals reads SI examples only")
    env = _include(source_dir, "03_environment.yml")["Environment"]
    buoys = _include(source_dir, "08_buoys.yml")["6DBuoys"]
    names = [b["Name"] for b in buoys]
    if len(set(names)) != len(names):
        raise ValueError("buoy names must be unique")
    if parent_name not in names:
        raise ValueError(f"no buoy named {parent_name!r}")
    for b in buoys:
        # A blank Connection matches no buoy, so a child would be silently
        # left out of the assembly (as for a line end, PR 8380 after-merge read).
        if not isinstance(b["Connection"], str) or not b["Connection"].strip():
            raise ValueError(f"buoy {b['Name']!r}: Connection must be a non-blank name, "
                             f"got {b['Connection']!r}")
    children = [b for b in buoys if b["Connection"] == parent_name]
    child_names = {b["Name"] for b in children}
    if any(b["Connection"] in child_names for b in buoys):
        raise ValueError("nested child buoys are not read")
    parts = [_named(buoys, parent_name), *children]
    components = []
    by_type: dict[str, int] = {}
    for index, b in enumerate(parts):
        checked = _checked_buoy(b, index == 0)
        local = checked["centre_of_mass_m"]
        centre = local if index == 0 else _turned_offset(
            checked["position_m"], checked["attitude_deg"], local)
        own = [[0.0] * 3 for _ in range(3)]
        for axis, value in enumerate(checked["moments_of_inertia_te_m2"]):
            own[axis][axis] = value * 1000.0
        rotation = _IDENTITY if index == 0 else _axis_rotation(checked["attitude_deg"])
        components.append({"name": b["Name"], "buoy_type": b["BuoyType"],
                           "mass_kg": checked["mass_te"] * 1000.0,
                           "displaced_volume_m3": _component_volume_m3(b),
                           "centre_of_mass_m": centre,
                           "inertia_about_own_centre_kg_m2": _turned_tensor(rotation, own)})
        by_type[b["BuoyType"]] = by_type.get(b["BuoyType"], 0) + 1
    lines, lines_not_summed = _parent_lines(source_dir, parent_name, child_names)
    rho = validate.positive("Environment Density", _yaml_number(env["Density"])) * 1000.0

    def sums(items: list[dict[str, Any]]) -> dict[str, float]:
        m = sum(c["mass_kg"] for c in items)
        v = sum(c["displaced_volume_m3"] for c in items)
        return {"mass_kg": m, "displaced_volume_m3": v,
                "submerged_weight_n": (m - rho * v) * STANDARD_GRAVITY}

    buoy_totals = sums(components)
    line_totals = {"line_count": len(lines),
                   "length_m": sum(line["length_m"] for line in lines),
                   "steel_volume_m3": sum(line["steel_volume_m3"] for line in lines),
                   "steel_mass_kg": sum(line["steel_mass_kg"] for line in lines),
                   "contents_mass_kg": sum(line["contents_mass_kg"] for line in lines),
                   **sums(lines)}
    whole = sums(components + lines)
    mass = validate.positive("assembly mass_kg", whole["mass_kg"])
    volume = whole["displaced_volume_m3"]
    not_established = [
        "assembly drag, added mass and slam inputs",
        "immersion dependence of lumped child buoys (OrcaFlex scaling rule not held)",
    ]
    if lines:
        not_established.append(
            "rotational inertia of line nodes about their own centres (not stated in Orcina "
            "'Line theory: Overview'); each line node is a point mass")
    if lines_not_summed:
        count = len(lines_not_summed)
        reasons = "; ".join(f"{n}: {why}" for n, why in lines_not_summed)
        not_established.insert(0, f"mass, displaced volume, centre of mass and inertia of the "
                                  f"{count} line{'s' if count != 1 else ''} with an end on the "
                                  f"assembly that {'are' if count != 1 else 'is'} not summed "
                                  f"({reasons})")
    massive = components + lines
    centre_of_mass = [sum(c["mass_kg"] * c["centre_of_mass_m"][axis] for c in massive) / mass
                      for axis in range(3)]
    inertia = [[0.0] * 3 for _ in range(3)]
    for c in massive:
        d = [x - x0 for x, x0 in zip(c["centre_of_mass_m"], centre_of_mass)]
        d2 = sum(v * v for v in d)
        for i in range(3):
            for j in range(3):
                inertia[i][j] += (c["inertia_about_own_centre_kg_m2"][i][j]
                                  + c["mass_kg"] * ((d2 if i == j else 0.0) - d[i] * d[j]))
    return {
        "parent": parent_name,
        "component_count": len(components),
        "components_by_type": by_type,
        "components": components,
        "lines": lines,
        "buoy_totals": buoy_totals,
        "line_totals": line_totals,
        "mass_kg": mass,
        "displaced_volume_m3": volume,
        "water_density_kg_m3": rho,
        "submerged_weight_n": whole["submerged_weight_n"],
        "centre_of_mass_m": centre_of_mass,
        "inertia_kg_m2": inertia,
        "lines_not_summed": [n for n, _ in lines_not_summed],
        "not_established": not_established,
    }


def _hydro_axes(buoy: dict[str, Any], key: str, *, default: Any = ...,
                nonnegative: bool = False) -> list:
    """Read one local vector. Only reference mass and Cm allow per-axis defaults."""
    values = buoy.get(key, [default] * 3) if default is not ... else buoy[key]
    name = f"{buoy['Name']} {key}"
    if not isinstance(values, list) or len(values) != 3:
        raise ValueError(f"{name} must hold three values")
    check = validate.non_negative if nonnegative else validate.finite
    result = []
    for value in values:
        if value is None:
            if key not in ("HydrodynamicMass", "FluidAccelerationForceCoefficient"):
                raise ValueError(f"{name} does not support '~'")
            result.append(None)
        else:
            result.append(check(name, _yaml_number(value)))
    return result


def assembly_lumped_hydrodynamics(source_dir: str | Path, parent_name: str, *,
                                  parent_depth_m: float | None = None,
                                  surface_elevation_m: Callable[[float, float], float] | None = None,
                                  surface_slope: Callable[[float, float], tuple[float, float]]
                                  | None = None,
                                  ) -> dict[str, Any]:
    """Added mass, drag and slam sums over the lumped parts of an assembly (#7305).

    With ``parent_depth_m`` omitted every part is fully submerged (proportion
    wet 1) and Height is unused. Otherwise each Height is finite and
    nonnegative. Depth, surface elevation and both components of the slope
    must be finite real numbers when supplied.
    With ``parent_depth_m``, the depth of the parent buoy origin below
    a flat water surface (m, negative above it; parent at attitude (0, 0, 0),
    z up), each lumped part's added mass and drag are scaled by its own
    proportion wet, as :func:`lumped_proportion_wet` gives it: PW = h_wet / h,
    h_wet = h/2 + depth of the part's centre of volume, held to 0 <= h_wet <= h,
    with h the part's ``Height`` (Orcina, "6D buoy theory: Overview",
    "Proportion wet", and "6D buoy theory: Lumped buoy added mass, damping and
    drag": reference mass PW M_ref and drag factor p = PW; retrieved
    25 Dec 2026). The centre of volume of a child is its ``CentreOfVolume``
    turned by its ``InitialAttitude`` and added to its ``InitialPosition``.
    The slam sums are inputs, not loads, and are not scaled.

    ``surface_elevation_m`` (needs ``parent_depth_m``) gives the water
    surface as an elevation eta(x, y) above still water, m, up positive, at
    the horizontal position (x, y) in the parent axes. Each lumped part's
    depth is then ``parent_depth_m - z_c + eta(x_c, y_c)`` at its centre of
    volume (x_c, y_c, z_c), after the lumped-buoy rule on "the depth of the
    specified centre of volume below the surface" (Orcina, "6D buoy theory:
    Overview", "Proportion wet", retrieved 25 Dec 2026). The surface is the
    caller's snapshot, and without ``surface_slope`` the depth is measured
    vertically. For a linear regular wave, :func:`airy_surface_elevation`
    gives the snapshot and :func:`assembly_wave_kinematics` the particle
    kinematics at the parts. ``surface_elevation_by_part`` gives eta at each
    lumped part.

    ``surface_slope`` (needs ``surface_elevation_m``) gives the surface
    gradient (d eta/dx, d eta/dy) at (x, y) for the same snapshot;
    :func:`airy_surface_slope` gives it for a linear regular wave. Each
    lumped part's depth is then measured normal to the tangent plane of the
    surface at (x_c, y_c): the vertical depth divided by
    sqrt(1 + (d eta/dx)^2 + (d eta/dy)^2), and its centre of wetted volume
    lies (1 - PW) h/2 from the centre of volume along the downward normal of
    that plane. Orcina, "6D buoy theory: Overview", "Buoyancy", "Lumped
    buoys" (retrieved 27 Dec 2026): the lumped buoy is treated as a cylinder
    "which pivots about its centre of volume such that its axis is always
    normal to the instantaneous water surface tangent plane". The tangent
    plane is taken at the point of the surface directly above the centre of
    volume, as that page states for spar cylinders; for lumped buoys the
    page does not name the point. ``surface_slope_by_part`` gives the
    gradient at each lumped part.

    The parts are the parent buoy and its lumped child buoys (one level, as
    in :func:`assembly_totals`). Spar children are excluded and named in
    ``excluded_spar_parts``: the added-mass reference volume of a spar-buoy
    cylinder is not held in the repository.

    Fully submerged (proportion wet 1):

    - ``added_mass_tensor_kg`` (3 x 3, parent axes): each part's diagonal
      values Ca x hydrodynamic mass are given along its own buoy axes
      (``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``,
      "Fluid inertia specified by diagonal values"), the hydrodynamic mass
      ``~`` meaning volume x water density and a value in te otherwise. A
      child part turned by its ``InitialAttitude`` adds R A R^T (the parent's
      own axes are the parent axes, so its attitude turns nothing), with R from
      :func:`_axis_rotation`; diagonal values method only. ``added_mass_kg``
      is the diagonal of that tensor; for parts at attitude (0, 0, 0) it is
      the plain axis-wise sum;
    - ``drag_cd_area_tensor_m2`` (3 x 3, parent axes): each part's
      diag(Cd x drag area) along its own buoy axes, turned as R D R^T. The
      lumped-buoy drag on each local axis is ``1/2 p rho Cd_i A_i v_i |v|``
      with ``|v|`` the magnitude of the whole relative velocity (Orcina,
      "6D buoy theory: Lumped buoy added mass, damping and drag", section
      "Drag", https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Lumpedbuoyaddedmass,dampinganddrag.htm,
      retrieved 25 Dec 2026). ``|v|`` does not change with the axes, so the
      drag of a turned part is that tensor times ``1/2 rho |v| v``; see
      :func:`assembly_drag_force_n`. No shielding or interaction between
      parts;
    - ``drag_cd_area_m2`` gives the diagonal of that tensor. For uniform flow
      along a parent axis, 0.5 rho (Cd A) v |v| gives only the axial component.
      Off-diagonal terms can produce transverse drag.
    - ``lumped_drag_parts``: per lumped part its proportion wet, its
      proportion-wet-scaled Cd x drag area tensor (parent axes) and its load
      point, the centre of wetted volume in parent axes. Orcina, "6D buoy
      theory: Overview": the hydrodynamic loads of a lumped buoy are scaled
      by the proportion wet and applied at the centre of wetted volume, taken
      (1 - PW) h/2 below the specified centre of volume (retrieved
      25 Dec 2026). Fully submerged, the load point is the centre of volume.
      :func:`assembly_drag_moment_nm` sums r x F over these parts. Each
      part also carries its proportion-wet-scaled ``added_mass_tensor_kg``
      (Ca x hydrodynamic mass) and ``fluid_inertia_tensor_kg`` (Cm x
      hydrodynamic mass, Cm ``~`` meaning 1 + Ca), turned into the parent
      axes, for :func:`assembly_wave_inertia`, and its proportion-wet-scaled
      ``rotational_added_inertia_tensor_kg_m2`` for
      :func:`assembly_rotational_added_moment`;
    - ``rotational_added_inertia_tensor_kg_m2`` (3 x 3, parent axes, kg.m2):
      the sum over the lumped parts of R diag(Ca^r I_ref) R^T x PW, with
      I_ref the part's ``HydrodynamicInertia`` (te.m2) and Ca^r its
      ``AddedInertiaCoefficient`` (``6d-buoys-lumped-properties.md``,
      "Fluid inertia specified by diagonal values"). Orcina, "6D buoy
      theory: Lumped buoy added mass, damping and drag" (retrieved
      26 Dec 2026): the instantaneous reference inertia is PW I_ref. A
      ``~`` reference inertia is refused: ``~`` is defined for the
      translational hydrodynamic mass only.

    ``slam_area_m2`` is the sum of the constant-coefficient slam areas, and
    ``slam_entry_cs_area_m2`` and ``slam_exit_cs_area_m2`` the sums of
    coefficient x area. They are totals over all parts, not a peak slam
    force: the parts reach the surface at different heights. A turned part
    adds to them like any other: Orcina, "6D buoy theory: Slam force"
    (retrieved 1 Jan 2027), takes each buoy as a cylinder with its axis
    along the instantaneous surface normal, with the half-span of a lumped
    buoy half its Height, and "Slamming theory" gives the constant-coefficient
    slam force as +/- 1/2 rho C A_w v_n^2 n along the surface normal n. The
    buoy's attitude turns neither the slam area nor the direction. Each entry
    of ``lumped_drag_parts`` carries its ``slam_area_m2``,
    ``slam_entry_cs_area_m2`` and ``slam_exit_cs_area_m2`` and its
    ``slam_direction``, the upward unit surface normal n in parent axes at
    the surface point above its centre of volume: (0, 0, 1) on a flat
    surface, (-d eta/dx, -d eta/dy, 1) / sqrt(1 + (d eta/dx)^2 + (d eta/dy)^2)
    with ``surface_slope``, and ``None`` without ``parent_depth_m`` (no surface
    is placed, and the parent may be turned). ``turned_lumped_parts`` names
    the lumped parts with a non-zero attitude.
    """
    source_dir = Path(source_dir)
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("assembly_lumped_hydrodynamics reads SI examples only")
    env = _include(source_dir, "03_environment.yml")["Environment"]
    buoys = _include(source_dir, "08_buoys.yml")["6DBuoys"]
    names = [b["Name"] for b in buoys]
    if len(set(names)) != len(names):
        raise ValueError("buoy names must be unique")
    if parent_name not in names:
        raise ValueError(f"no buoy named {parent_name!r}")
    if parent_depth_m is not None:
        try:
            parent_depth_m = validate.finite("parent_depth_m", parent_depth_m)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    if surface_elevation_m is not None:
        if parent_depth_m is None:
            raise ValueError("surface_elevation_m needs parent_depth_m")
        if not callable(surface_elevation_m):
            raise ValueError(f"surface_elevation_m must be callable eta(x, y), got {surface_elevation_m!r}")
    if surface_slope is not None:
        if surface_elevation_m is None:
            raise ValueError("surface_slope needs surface_elevation_m")
        if not callable(surface_slope):
            raise ValueError(f"surface_slope must be callable (x, y) -> (d eta/dx, d eta/dy), "
                             f"got {surface_slope!r}")
    for b in buoys:
        # A blank Connection matches no buoy, so a child would be silently
        # left out of the assembly (as for a line end, PR 8380 after-merge read).
        if not isinstance(b["Connection"], str) or not b["Connection"].strip():
            raise ValueError(f"buoy {b['Name']!r}: Connection must be a non-blank name, "
                             f"got {b['Connection']!r}")
    children = [b for b in buoys if b["Connection"] == parent_name]
    child_names = {b["Name"] for b in children}
    if any(b["Connection"] in child_names for b in buoys):
        raise ValueError("nested child buoys are not read")
    parent = _named(buoys, parent_name)
    if parent_depth_m is not None and any(
            a != 0.0 for a in _hydro_axes(parent, "InitialAttitude", default=0.0)):
        raise ValueError("parent_depth_m needs the parent buoy at attitude (0, 0, 0)")
    parts = [parent, *children]
    rho = validate.positive("Density", _yaml_number(env["Density"])) * 1000.0
    wet_by_part: dict[str, float] | None = None if parent_depth_m is None else {}
    eta_by_part: dict[str, float] | None = None if surface_elevation_m is None else {}
    slope_by_part: dict[str, list[float]] | None = None if surface_slope is None else {}
    added = [[0.0] * 3 for _ in range(3)]
    rotational = [[0.0] * 3 for _ in range(3)]
    cd_area = [[0.0] * 3 for _ in range(3)]
    slam_area = slam_entry = slam_exit = 0.0
    lumped, spars, turned = 0, [], []
    drag_parts: list[dict[str, Any]] = []
    for b in parts:
        if b["BuoyType"] == "Spar buoy":
            spars.append(b["Name"])
            continue
        if b["BuoyType"] != "Lumped buoy":
            raise ValueError(f"buoy type {b['BuoyType']!r} is not supported")
        if b.get("LumpedBuoyAddedMassMethod", "Diagonal values") != "Diagonal values":
            raise ValueError(f"lumped part {b['Name']!r}: only the diagonal values method is read")
        if b is not parent and "InitialAttitude" not in b:
            raise ValueError(f"child buoy {b['Name']!r} needs InitialAttitude")
        attitude = _hydro_axes(b, "InitialAttitude", default=0.0)
        is_turned = any(a != 0.0 for a in attitude)
        displaced = validate.non_negative("Volume", _yaml_number(b["Volume"])) * rho
        local = [[0.0] * 3 for _ in range(3)]
        local_drag = [[0.0] * 3 for _ in range(3)]
        local_moment_drag = [[0.0] * 3 for _ in range(3)]
        local_cm = [[0.0] * 3 for _ in range(3)]
        local_rot = [[0.0] * 3 for _ in range(3)]
        masses = _hydro_axes(b, "HydrodynamicMass", nonnegative=True)
        coefficients = _hydro_axes(b, "AddedMassCoefficient")
        drag_cd = _hydro_axes(b, "DragForceCoefficient")
        drag_area = _hydro_axes(b, "DragArea", nonnegative=True)
        inertia_ref = _hydro_axes(b, "HydrodynamicInertia", default=0.0, nonnegative=True)
        inertia_ca = _hydro_axes(b, "AddedInertiaCoefficient", default=0.0)
        cm_values = _hydro_axes(b, "FluidAccelerationForceCoefficient", default=None)
        moment_area = _hydro_axes(b, "DragAreaMoment", default=0.0, nonnegative=True)
        moment_cd = _hydro_axes(b, "DragMomentCoefficient", default=0.0)
        for axis in range(3):
            reference = masses[axis]
            mass = displaced if reference is None else reference * 1000.0
            ca = coefficients[axis]
            local[axis][axis] = ca * mass
            # Cm '~' means 1 + Ca (6d-buoys-lumped-properties.md, diagonal values).
            cm = 1.0 + ca if cm_values[axis] is None else cm_values[axis]
            local_cm[axis][axis] = cm * mass
            local_drag[axis][axis] = drag_cd[axis] * drag_area[axis]
            local_moment_drag[axis][axis] = moment_cd[axis] * moment_area[axis]
            local_rot[axis][axis] = inertia_ca[axis] * inertia_ref[axis] * 1000.0
        if is_turned and b is not parent:  # the parent axes are the parent buoy's own
            rotation = _axis_rotation(attitude)
            part_added = _turned_tensor(rotation, local)
            part_drag = _turned_tensor(rotation, local_drag)
            part_moment_drag = _turned_tensor(rotation, local_moment_drag)
            part_cm = _turned_tensor(rotation, local_cm)
            part_rot = _turned_tensor(rotation, local_rot)
        else:
            part_added, part_drag, part_cm = local, local_drag, local_cm
            part_rot = local_rot
            part_moment_drag = local_moment_drag
        wet = 1.0
        own_centre = _hydro_axes(b, "CentreOfVolume")
        centre = own_centre if b is parent else _turned_offset(
            _hydro_axes(b, "InitialPosition"), attitude, own_centre)
        load_point = centre
        normal = None
        if wet_by_part is not None:
            normal = (0.0, 0.0, 1.0)  # upward unit normal of the surface plane
            height = validate.non_negative("Height", _yaml_number(b["Height"]))
            eta = 0.0
            cosine = 1.0
            if surface_elevation_m is not None:
                eta = surface_elevation_m(centre[0], centre[1])
                try:
                    eta = validate.finite(f"surface_elevation_m at {b['Name']!r}", eta)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
                eta_by_part[b["Name"]] = eta
            if surface_slope is not None:
                slope = surface_slope(centre[0], centre[1])
                gradient = validate.finite_values(f"surface_slope at {b['Name']!r}", slope)
                if not isinstance(slope, (tuple, list)) or gradient.shape != (2,):
                    raise ValueError(f"surface_slope at {b['Name']!r} must return two finite "
                                     f"numbers (d eta/dx, d eta/dy), got {slope!r}")
                sx, sy = gradient.tolist()
                slope_by_part[b["Name"]] = [sx, sy]
                norm = math.sqrt(1.0 + sx * sx + sy * sy)
                cosine = 1.0 / norm
                normal = (-sx / norm, -sy / norm, 1.0 / norm)
            # Distance from the centre to the plane along its normal; the
            # vertical depth when the plane is flat.
            depth = (float(parent_depth_m) - centre[2] + float(eta)) * cosine
            wet = lumped_proportion_wet({"id": b["Name"], "height_m": height}, depth)
            wet_by_part[b["Name"]] = wet
            # Move from the centre of volume along the downward surface normal.
            offset = (1.0 - wet) * height / 2.0
            load_point = [centre[i] - offset * normal[i] for i in range(3)]
        area = validate.non_negative("LumpedBuoySlamArea", _yaml_number(b["LumpedBuoySlamArea"]))
        entry, exit_ = b["LumpedBuoySlamForceDataEntry"], b["LumpedBuoySlamForceDataExit"]
        if not all(isinstance(v, (int, float)) for v in (entry, exit_)):
            raise ValueError(f"lumped part {b['Name']!r}: variable slam data are not read")
        entry_cs = _finite_number(entry, "LumpedBuoySlamForceDataEntry") * area
        exit_cs = _finite_number(exit_, "LumpedBuoySlamForceDataExit") * area
        drag_parts.append({"name": b["Name"], "proportion_wet": wet,
                           "slam_area_m2": area,
                           "slam_entry_cs_area_m2": entry_cs,
                           "slam_exit_cs_area_m2": exit_cs,
                           "slam_direction": None if normal is None else list(normal),
                           "load_point_m": load_point,
                           # where the surface snapshot was read (the centre of volume)
                           "surface_point_m": [centre[0], centre[1]],
                           "cd_area_tensor_m2": [[wet * v for v in row] for row in part_drag],
                           "cd_moment_area_tensor_m5": [[wet * v for v in row]
                                                        for row in part_moment_drag],
                           "added_mass_tensor_kg": [[wet * v for v in row]
                                                    for row in part_added],
                           "fluid_inertia_tensor_kg": [[wet * v for v in row]
                                                       for row in part_cm],
                           "rotational_added_inertia_tensor_kg_m2": [[wet * v for v in row]
                                                                     for row in part_rot]})
        for i in range(3):
            for j in range(3):
                added[i][j] += wet * part_added[i][j]
                rotational[i][j] += wet * part_rot[i][j]
                cd_area[i][j] += wet * part_drag[i][j]
        if is_turned:
            turned.append(b["Name"])
        slam_area += area
        slam_entry += entry_cs
        slam_exit += exit_cs
        lumped += 1
    not_established = [
        "partial submergence: the proportion wet scaling of each part is not applied "
        "(give parent_depth_m)" if parent_depth_m is None else
        "wave-surface elevation at the parts: the surface is taken flat and static"
        if surface_elevation_m is None else
        ("surface given as a static snapshot eta(x, y): vertical depth below it, not normal "
         "to the tangent plane of a sloped surface (give surface_slope); wave kinematics only "
         "through assembly_wave_kinematics (linear regular wave)" if surface_slope is None else
         "surface given as a static snapshot eta(x, y) with its slope: depth normal to the "
         "tangent plane directly above each part's centre of volume (the point is assumed "
         "for lumped buoys); wave kinematics only through assembly_wave_kinematics "
         "(linear regular wave)"),
        "shielding between parts",
    ]
    if spars:
        not_established.insert(0, "added mass and drag of the spar parts "
                                  f"({', '.join(spars)}): spar-buoy added-mass reference "
                                  "volume not held")
    return {
        "parent": parent_name,
        "lumped_part_count": lumped,
        "excluded_spar_parts": spars,
        "turned_lumped_parts": turned,
        "parent_depth_m": parent_depth_m,
        "proportion_wet_by_part": wet_by_part,
        "surface_elevation_by_part": eta_by_part,
        "surface_slope_by_part": slope_by_part,
        "water_density_kg_m3": rho,
        "water_depth_m": _water_depth(env),
        "added_mass_tensor_kg": added,
        "added_mass_kg": [added[axis][axis] for axis in range(3)],
        "rotational_added_inertia_tensor_kg_m2": rotational,
        "drag_cd_area_tensor_m2": cd_area,
        "drag_cd_area_m2": [cd_area[axis][axis] for axis in range(3)],
        "lumped_drag_parts": drag_parts,
        "slam_area_m2": slam_area,
        "slam_entry_cs_area_m2": slam_entry,
        "slam_exit_cs_area_m2": slam_exit,
        "not_established": not_established,
    }


def _finite_number(value: Any, name: str) -> float:
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(f"{name} must be a finite number") from exc


def _airy(wave: Any) -> Any:
    if not isinstance(wave, AiryWave):
        raise ValueError(f"wave must be an AiryWave (linear theory), got {type(wave).__name__}")
    return wave


def _airy_phase(wave: Any, x: float, y: float, heading_deg: float, time_s: float) -> float:
    if isinstance(wave, _DopplerAiryWave) and (heading_deg - wave.heading_deg) % 360 != 0:
        raise ValueError("heading_deg differs from the Doppler current projection")
    beta = math.radians(heading_deg)
    phase = wave.k * (x * math.cos(beta) + y * math.sin(beta)) - wave.omega * time_s
    return _finite_number(phase, "wave phase")


def airy_surface_elevation(wave: Any, *, heading_deg: float = 0.0,
                           time_s: float = 0.0) -> Callable[[float, float], float]:
    """Surface elevation eta(x, y) of a linear regular wave at one instant, m (#7305).

    ``wave`` is a :class:`digitalmodel.wave_loads.theory.AiryWave`.
    eta = H/2 cos(theta), theta = k (x cos(beta) + y sin(beta)) - omega t,
    beta = ``heading_deg`` from the parent x axis toward y, the direction the
    wave travels (DNV-RP-C205, October 2010, Section 3.2.2, Table 3-1). The
    callable is the ``surface_elevation_m`` input of
    :func:`assembly_lumped_hydrodynamics`; :func:`assembly_wave_kinematics`
    then gives the particle kinematics at the parts for the same instant.
    """
    wave = _airy(wave)
    heading_deg = _finite_number(heading_deg, "heading_deg")
    time_s = _finite_number(time_s, "time_s")

    def eta(x: float, y: float) -> float:
        phase = _airy_phase(wave, _finite_number(x, "x"), _finite_number(y, "y"), heading_deg, time_s)
        return float(wave.surface(phase))

    return eta


def airy_surface_slope(wave: Any, *, heading_deg: float = 0.0,
                       time_s: float = 0.0) -> Callable[[float, float], tuple[float, float]]:
    """Surface gradient (d eta/dx, d eta/dy) of a linear regular wave at one instant (#7305).

    The derivative of :func:`airy_surface_elevation` for the same wave,
    heading and instant: d eta/dx = -H/2 k sin(theta) cos(beta) and
    d eta/dy = -H/2 k sin(theta) sin(beta). The callable is the
    ``surface_slope`` input of :func:`assembly_lumped_hydrodynamics`.
    """
    wave = _airy(wave)
    heading_deg = _finite_number(heading_deg, "heading_deg")
    time_s = _finite_number(time_s, "time_s")
    beta = math.radians(heading_deg)

    def slope(x: float, y: float) -> tuple[float, float]:
        phase = _airy_phase(wave, _finite_number(x, "x"), _finite_number(y, "y"), heading_deg, time_s)
        amplitude = -0.5 * wave.height * wave.k * math.sin(phase)
        return (amplitude * math.cos(beta), amplitude * math.sin(beta))

    return slope


@dataclass(frozen=True, kw_only=True)
class _DopplerAiryWave(AiryWave):
    """Keep the absolute clock and projection direction with the intrinsic wave."""

    absolute_period_s: float
    heading_deg: float


def _profile_shift(period: float, depth: float, profile: list[tuple[float, list[float]]],
                   beta: float) -> tuple[float, float, float]:
    """Solve the coupled shear Doppler relation for k, with V = V(k) inside it.

    Find the smallest k > 0 with sigma(k) = omega - k V(k) equal to
    sqrt(g k tanh(kd)); sigma > 0 there by construction, and the residual is
    omega > 0 at k = 0+. V(k) is the profile's exact weighted mean: the
    wave_loads effective_inline_current kernel integrated by parts on each
    linear segment. The surface term is U(0). Each slope contributes
    -U' [cosh(2k(z+d))] / (2k sinh(2kd)) between its endpoints. Factoring
    the exponentials avoids overflow and resolves even thin surface layers.
    The uniform solver is not iterated, because the current at an
    intermediate k can block it although the coupled relation has a root.
    Blocking is declared only when no root exists up to the scan limit
    50 omega^2/g + 50/d (the wave_loads.theory.apparent_period limit).
    """
    from scipy.optimize import brentq

    if profile[0][0] != 0 or profile[-1][0] != -depth:
        raise ValueError("current_profile must run from still water (z=0) to the seabed (z=-depth_m)")
    if any(v[2] != 0 for _, v in profile):
        raise ValueError("current_profile must be horizontal, with no vertical current")
    points = [(z, v[0] * math.cos(beta) + v[1] * math.sin(beta)) for z, v in profile]
    omega = 2 * math.pi / period

    def mean(k: float) -> float:
        q = 2 * k
        total = points[0][1]
        for (top, u), (bottom, v) in zip(points, points[1:]):
            span = q * (top - bottom)
            if not 0 < span < math.inf:
                raise ValueError("current_profile segment is outside numerical range")
            weight = (math.exp(q * top) * math.expm1(-q * (2 * depth + top + bottom))
                      / math.expm1(-2 * q * depth) * (-math.expm1(-span) / span))
            total -= (u - v) * weight
        return total

    def residual(k: float) -> float:
        return omega - k * mean(k) - math.sqrt(G * k * math.tanh(k * depth))

    k_max = 50.0 * omega**2 / G + 50.0 / depth
    grid = [1e-9 / depth * (k_max * depth / 1e-9) ** (i / 1999) for i in range(2000)]
    previous = grid[0]
    for k in grid[1:]:
        if residual(k) <= 0:
            k = brentq(residual, previous, k, xtol=1e-15, rtol=4 * 2.220446049250313e-16,
                       maxiter=500)
            inline = mean(k)
            sigma = omega - k * inline
            if not sigma > 0:
                break
            return 2 * math.pi / sigma, k, inline
        previous = k
    raise ValueError("current opposes the wave strongly enough to block it")


def doppler_airy_wave(height_m: float, period_s: float, depth_m: float, *,
                      current_m_s: Iterable[float] | None = None, heading_deg: float = 0.0,
                      stretching: str = "wheeler",
                      current_profile: list[dict[str, Any]] | None = None) -> dict[str, Any]:
    """Linear wave of absolute period ``period_s`` on a horizontal current (#7305).

    Supply one uniform [x, y, z] velocity or a piecewise linear profile in
    :func:`assembly_wave_drag` format from z=0 down to z=-depth_m. Project
    onto the propagation heading (degrees from x towards y). For shear,
    the effective speed V is the weighted mean of the projected profile
    with weight 2k cosh(2k(z+d))/sinh(2kd). This is an assumed approximation
    for dispersion. Use the returned profile itself for drag at each part.

    Solve (omega - k V)^2 = g k tanh(k d) with omega = 2 pi / period_s
    and sigma = omega - k V > 0, taking the smallest such k. For a profile
    V = V(k) is solved together with k, not iterated through the uniform
    solver, so an intermediate V cannot report false blocking. API RP 2A-WSD, 21st ed., Sec. 2.3.1b(1)
    and commentary C2.3.1b(1) are assumed locators (wave_basis_register.yml,
    api2a.current.doppler). DNV-RP-C205, October 2010, Sec. 6.1.2.3 is
    context only. Apply the module breaking screen at the intrinsic period
    (Secs. 3.4.6.1-2). Applicability to shear is assumed.

    Pass the returned ``wave``, ``heading_deg`` and ``time_s = time_factor * t``
    to :func:`airy_surface_elevation` and :func:`assembly_wave_kinematics`
    for absolute time t. The intrinsic period T_app = 2 pi / sigma sets
    velocity amplitudes. The factor T_app / period_s advances phase at omega.
    """
    try:
        height = validate.positive("height_m", height_m)
        period = validate.positive("period_s", period_s)
        depth = validate.positive("depth_m", depth_m)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    heading = _finite_number(heading_deg, "heading_deg")
    beta = math.radians(heading)
    if current_profile is not None:
        if current_m_s is not None:
            raise ValueError("give current_m_s or current_profile, not both")
        profile = _current_profile(current_profile)
        intrinsic, k, inline = _profile_shift(period, depth, profile, beta)
        drag_input = {"current_profile": [{"z_m": z, "velocity_m_s": v} for z, v in profile]}
    else:
        if current_m_s is None:
            raise ValueError("give current_m_s or current_profile")
        current = _three_finite(current_m_s, "current_m_s")
        if current[2] != 0.0:
            raise ValueError("current_m_s must be horizontal, with no vertical current")
        inline = current[0] * math.cos(beta) + current[1] * math.sin(beta)
        if abs(inline) < 1e-15:
            inline = 0.0
        intrinsic, k, _ = apparent_period(period, depth, inline)
        drag_input = {"current_m_s": current}
    wave = _DopplerAiryWave(height=height, period=intrinsic, depth=depth, stretching=stretching,
                            absolute_period_s=period, heading_deg=heading)
    if not math.isclose(wave.k, k, rel_tol=1e-9):
        raise ValueError("current and period_s give inconsistent Doppler and Airy wave numbers")
    limit = breaking_height(intrinsic, depth)
    if not height < limit:
        raise ValueError(f"height_m must be below the breaking limit {limit} m")
    return {
        "wave": wave,
        "absolute_period_s": period,
        "intrinsic_period_s": intrinsic,
        "wave_number_rad_m": k,
        "inline_current_m_s": inline,
        **drag_input,
        "heading_deg": heading,
        "time_factor": intrinsic / period,
        "method": "Doppler shift using wave_loads.theory.apparent_period for a uniform current "
                  "and the coupled root of (omega - k V(k))^2 = g k tanh(kd) for a profile. "
                  "Effective current "
                  "and API RP 2A-WSD 21st ed. Sec. 2.3.1b(1) attribution assumed. "
                  "Breaking screen DNV-RP-C205 (October 2010) Secs. 3.4.6.1-2.",
        "not_established": [
            "exact wave kinematics in shear and the effect of shear on breaking",
            "API RP 2A-WSD sub-clause and figure not confirmed from a public source",
        ],
    }


def assembly_wave_kinematics(hydro: dict[str, Any], wave: Any, *, heading_deg: float = 0.0,
                             time_s: float = 0.0) -> dict[str, Any]:
    """Linear wave particle velocity and acceleration at the lumped parts (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics` with
    ``parent_depth_m`` and ``surface_elevation_m`` given by
    :func:`airy_surface_elevation` for the same ``wave``, ``heading_deg`` and
    ``time_s``; the surface elevation at each part is checked against the
    wave (1e-9 m), as are both surface slope components when supplied
    (absolute tolerance 1e-9). The wave depth must match the example's water depth.

    Kinematics are taken at each part's load point, the centre of wetted
    volume of ``lumped_drag_parts``, in still-water coordinates (z up, parent
    origin at z = -``parent_depth_m``, parent at attitude (0, 0, 0)):
    u = omega H/2 cosh(k(z+d))/sinh(kd) cos(theta) along beta,
    w = omega H/2 sinh(k(z+d))/sinh(kd) sin(theta), and their local time
    derivatives (DNV-RP-C205, October 2010, Section 3.2.2, Table 3-1). With
    ``wave.stretching == "wheeler"`` z is stretched to d (z - eta)/(d + eta)
    (DNV-RP-C205, October 2010, Sections 3.3.3.1-2). Using linear elevation
    is a modelling assumption that can underpredict kinematics (Sections
    3.3.3.2 and 3.3.3.4). A dry part has no kinematics and is named in
    ``dry_parts``.

    ``velocity_m_s`` and ``acceleration_m_s2`` are [x, y, z] in the parent
    axes: the fluid velocity input of the relative-velocity drag and the
    fluid acceleration of the inertia load. For a Doppler wave the latter
    stays in the intrinsic frame (sigma squared). The separate
    ``fixed_point_acceleration_m_s2`` differentiates phase at a fixed point
    in absolute time (omega sigma). This first-order derivative holds the
    evaluation depth fixed, including after Wheeler stretching. It excludes
    motion of the wetted centre and derivatives of the stretching map.
    """
    wave = _airy(wave)
    heading_deg = _finite_number(heading_deg, "heading_deg")
    time_s = _finite_number(time_s, "time_s")
    parent_depth = hydro.get("parent_depth_m")
    eta_by_part = hydro.get("surface_elevation_by_part")
    slope_by_part = hydro.get("surface_slope_by_part")
    if slope_by_part is not None:
        slope = airy_surface_slope(wave, heading_deg=heading_deg, time_s=time_s)
    if parent_depth is None or eta_by_part is None:
        raise ValueError("hydro needs parent_depth_m and the surface_elevation_m of this wave "
                         "(airy_surface_elevation)")
    parent_depth = _finite_number(parent_depth, "parent_depth_m")
    depth = _finite_number(hydro["water_depth_m"], "water_depth_m")
    if not math.isclose(float(wave.depth), depth, rel_tol=1e-12):
        raise ValueError(f"wave depth {wave.depth} m differs from the example water depth "
                         f"{depth} m")
    beta = math.radians(heading_deg)
    a, omega, k = 0.5 * float(wave.height), float(wave.omega), float(wave.k)
    absolute_period = wave.absolute_period_s if isinstance(wave, _DopplerAiryWave) else wave.period
    time_factor = wave.period / absolute_period
    by_part: dict[str, Any] = {}
    dry: list[str] = []
    for part in hydro["lumped_drag_parts"]:
        name = part["name"]
        x, y, z_local = _three_finite(part["load_point_m"], f"{name} load_point_m")
        # The snapshot eta was read at the centre of volume; with a surface
        # slope the load point lies off that vertical, so check eta there and
        # evaluate the kinematics at the load point.
        x_s, y_s = part.get("surface_point_m", [x, y])
        snapshot = float(wave.surface(_airy_phase(wave, _finite_number(x_s, f"{name} x"),
                                                  _finite_number(y_s, f"{name} y"),
                                                  heading_deg, time_s)))
        surface = _finite_number(eta_by_part.get(name), f"{name} surface elevation")
        if not abs(snapshot - surface) <= 1e-9:
            raise ValueError(f"surface elevation at {name!r} ({eta_by_part[name]} m) is not this "
                             f"wave's ({snapshot} m) at heading {heading_deg} deg, time {time_s} s")
        if slope_by_part is not None:
            gradient = validate.finite_values(f"{name} surface slope", slope_by_part.get(name))
            expected = slope(x_s, y_s)
            if gradient.shape != (2,) or any(
                abs(actual - target) > 1e-9 for actual, target in zip(gradient, expected)
            ):
                raise ValueError(f"surface slope at {name!r} differs from this wave's "
                                 f"at heading {heading_deg} deg, time {time_s} s")
        theta = _airy_phase(wave, x, y, heading_deg, time_s)
        eta = float(wave.surface(theta))
        wet = _finite_number(part["proportion_wet"], f"{name} proportion_wet")
        if not 0 <= wet <= 1:
            raise ValueError(f"{name} proportion_wet must lie in [0, 1]")
        if wet == 0.0:
            by_part[name] = None
            dry.append(name)
            continue
        z = z_local - parent_depth
        if z < -depth:
            raise ValueError(f"load point of {name!r} at z {z} m is below the seabed")
        zk = depth * (z - eta) / (depth + eta) if wave.stretching == "wheeler" else z
        # Factor out exp(kd) so deep water does not overflow sinh(kd).
        denominator = -math.expm1(-2 * k * depth)
        direct, reflected = math.exp(k * zk), math.exp(-k * (zk + 2 * depth))
        ch = (direct + reflected) / denominator
        sh = (direct - reflected) / denominator
        u = omega * a * ch * math.cos(theta)
        w = omega * a * sh * math.sin(theta)
        dudt = omega**2 * a * ch * math.sin(theta)
        dwdt = -omega**2 * a * sh * math.cos(theta)
        acceleration = [dudt * math.cos(beta), dudt * math.sin(beta), dwdt]
        by_part[name] = {
            "point_m": [x, y, z],
            "surface_elevation_m": eta,
            "snapshot_surface_elevation_m": snapshot,
            "velocity_m_s": [u * math.cos(beta), u * math.sin(beta), w],
            "acceleration_m_s2": acceleration,
            "fixed_point_acceleration_m_s2": [a_i * time_factor for a_i in acceleration],
        }
    return {
        "parent": hydro["parent"],
        "heading_deg": heading_deg,
        "time_s": time_s,
        "wave_height_m": float(wave.height),
        "wave_period_s": float(wave.period),
        "absolute_period_s": absolute_period,
        "absolute_time_s": time_s / time_factor,
        "water_depth_m": depth,
        "stretching": wave.stretching,
        "by_part": by_part,
        "dry_parts": dry,
        "method": "linear (Airy) regular wave, DNV-RP-C205 (October 2010) Section 3.2.2 "
                  "Table 3-1. Wheeler stretching Section 3.3.3.1, with Section 3.3.3.2, uses linear "
                  "elevation here as a modelling assumption (Section 3.3.3.2 recommends "
                  "nonlinear elevation input) that can underpredict kinematics. "
                  "Fixed-point derivative at frozen evaluation depth (assumed) uses "
                  "absolute phase frequency.",
        "not_established": [
            "irregular sea and nonlinear (Stokes, stream function) kinematics at the parts",
            "current, and the motion of the parts (relative velocity is the caller's step)",
            "kinematics normal to the tangent plane of a sloped surface; vertical depth used",
        ],
    }


def assembly_drag_force_n(hydro: dict[str, Any], velocity_m_s: Iterable[float]) -> list[float]:
    """Drag of an assembly's lumped parts for one uniform relative velocity, N (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics` and
    ``velocity_m_s`` the fluid velocity relative to the structure in the
    parent axes, m/s. The resultant need not be parallel to the flow.

        F = 1/2 rho |v| T v

    with ``T`` its ``drag_cd_area_tensor_m2``. On each local buoy axis this is
    the theory-page drag ``1/2 rho Cd_i A_i v_i |v|`` (whole speed, not the
    component), so for oblique flow it is not ``1/2 rho Cd A v_i |v_i|``.
    """
    velocity = list(velocity_m_s)
    if len(velocity) != 3 or not all(
            isinstance(v, (int, float)) and not isinstance(v, bool) and math.isfinite(v)
            for v in velocity):
        raise ValueError("velocity_m_s must be three finite values")
    speed = math.sqrt(sum(v * v for v in velocity))
    tensor = hydro["drag_cd_area_tensor_m2"]
    rho = float(hydro["water_density_kg_m3"])
    return [0.5 * rho * speed * sum(tensor[i][k] * velocity[k] for k in range(3))
            for i in range(3)]


def _three_finite(values: Iterable[float], name: str) -> list[float]:
    try:
        out = list(values)
    except TypeError as exc:
        raise ValueError(f"{name} must be three finite values") from exc
    if len(out) != 3 or isinstance(values, (str, bytes, bytearray, dict, set)):
        raise ValueError(f"{name} must be three finite values")
    return [_finite_number(v, name) for v in out]


def assembly_drag_moment_nm(hydro: dict[str, Any], velocity_m_s: Iterable[float], *,
                            about_m: Iterable[float] = (0.0, 0.0, 0.0)) -> list[float]:
    """Drag moment of an assembly's lumped parts for one uniform relative velocity, N m (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics`,
    ``velocity_m_s`` the fluid velocity relative to the structure in the
    parent axes, m/s, and ``about_m`` the moment point in the parent axes, m
    (default the parent origin). Each lumped part p carries the drag

        F_p = 1/2 rho |v| T_p v

    with ``T_p`` its proportion-wet-scaled ``cd_area_tensor_m2``, applied at
    its ``load_point_m`` r_p, the centre of wetted volume (Orcina, "6D buoy
    theory: Overview", retrieved 25 Dec 2026). The moment is

        M = sum_p (r_p - about) x F_p

    so its sum of forces equals :func:`assembly_drag_force_n`. A uniform
    translation gives no rotational drag of the parts themselves (their
    angular velocity is zero); for a turning assembly see
    :func:`assembly_rotating_drag`. Shielding between parts and spar parts
    are not included.
    """
    velocity = _three_finite(velocity_m_s, "velocity_m_s")
    about = _three_finite(about_m, "about_m")
    speed = math.sqrt(sum(v * v for v in velocity))
    rho = float(hydro["water_density_kg_m3"])
    moment = [0.0, 0.0, 0.0]
    for part in hydro["lumped_drag_parts"]:
        tensor = part["cd_area_tensor_m2"]
        f = [0.5 * rho * speed * sum(tensor[i][k] * velocity[k] for k in range(3))
             for i in range(3)]
        r = [x - x0 for x, x0 in zip(part["load_point_m"], about)]
        moment[0] += r[1] * f[2] - r[2] * f[1]
        moment[1] += r[2] * f[0] - r[0] * f[2]
        moment[2] += r[0] * f[1] - r[1] * f[0]
    return moment


def assembly_rotating_drag(hydro: dict[str, Any], *, fluid_velocity_m_s: Iterable[float],
                           angular_velocity_rad_s: Iterable[float],
                           structure_velocity_m_s: Iterable[float] = (0.0, 0.0, 0.0),
                           about_m: Iterable[float] = (0.0, 0.0, 0.0)) -> dict[str, Any]:
    """Drag of an assembly's lumped parts with the assembly turning, N and N m (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics`. All
    vectors are in the parent axes: ``fluid_velocity_m_s`` the uniform water
    velocity, m/s; ``structure_velocity_m_s`` the assembly velocity at the
    point ``about_m``, m/s; ``angular_velocity_rad_s`` the assembly angular
    velocity w, rad/s; ``about_m`` the reference point O, m. The fluid has no
    angular velocity. Orcina, "6D buoy theory: Lumped buoy added mass, damping
    and drag", section "Drag" (retrieved 25 Dec 2026), gives per part p:

        u_p = v_fluid - V - w x (r_p - O)
        F_p = 1/2 rho |u_p| T_p u_p
        m_p = -1/2 rho |w| R_p w

    with ``T_p`` its proportion-wet-scaled ``cd_area_tensor_m2``, r_p its
    ``load_point_m`` (centre of wetted volume) and ``R_p`` its
    proportion-wet-scaled ``cd_moment_area_tensor_m5`` (rotational drag
    coefficient times drag area moment, turned into the parent axes). The
    result holds the total force, the total moment about O
    (sum (r_p - O) x F_p + sum m_p) and ``part_moment_nm`` (sum m_p alone).
    With w = 0 and V = 0 the force and moment equal :func:`assembly_drag_force_n`
    and :func:`assembly_drag_moment_nm`. Shielding between parts, spar parts
    and the wave-surface elevation at the parts are not included.
    """
    fluid = _three_finite(fluid_velocity_m_s, "fluid_velocity_m_s")
    omega = _three_finite(angular_velocity_rad_s, "angular_velocity_rad_s")
    structure = _three_finite(structure_velocity_m_s, "structure_velocity_m_s")
    about = _three_finite(about_m, "about_m")
    rho = float(hydro["water_density_kg_m3"])
    spin = math.sqrt(sum(w * w for w in omega))
    force, moment, part_moment = [0.0, 0.0, 0.0], [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]
    for part in hydro["lumped_drag_parts"]:
        r = [x - x0 for x, x0 in zip(part["load_point_m"], about)]
        swept = [omega[1] * r[2] - omega[2] * r[1], omega[2] * r[0] - omega[0] * r[2],
                 omega[0] * r[1] - omega[1] * r[0]]
        u = [fluid[i] - structure[i] - swept[i] for i in range(3)]
        speed = math.sqrt(sum(c * c for c in u))
        tensor = part["cd_area_tensor_m2"]
        f = [0.5 * rho * speed * sum(tensor[i][k] * u[k] for k in range(3)) for i in range(3)]
        rotational = part.get("cd_moment_area_tensor_m5", [[0.0] * 3 for _ in range(3)])
        m = [-0.5 * rho * spin * sum(rotational[i][k] * omega[k] for k in range(3))
             for i in range(3)]
        for i in range(3):
            force[i] += f[i]
            part_moment[i] += m[i]
        moment[0] += r[1] * f[2] - r[2] * f[1] + m[0]
        moment[1] += r[2] * f[0] - r[0] * f[2] + m[1]
        moment[2] += r[0] * f[1] - r[1] * f[0] + m[2]
    return {"force_n": force, "moment_nm": moment, "part_moment_nm": part_moment,
            "about_m": about}


def assembly_wave_drag(hydro: dict[str, Any], kinematics: dict[str, Any], *,
                       current_m_s: Iterable[float] = (0.0, 0.0, 0.0),
                       structure_velocity_m_s: Iterable[float] = (0.0, 0.0, 0.0),
                       about_m: Iterable[float] = (0.0, 0.0, 0.0),
                       current_profile: list[dict[str, Any]] | None = None) -> dict[str, Any]:
    """Drag of the lumped parts from the wave velocity at each part, N and N m (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics` and
    ``kinematics`` that of :func:`assembly_wave_kinematics` for the same
    hydro (water depth, each part's point and surface elevation). In the parent
    axes, ``current_m_s`` is a uniform current added to the wave particle
    velocity, ``structure_velocity_m_s`` the translation velocity of the
    assembly (no turning; see :func:`assembly_rotating_drag`) and
    ``about_m`` the moment point. Per wet part p (Orcina, "6D buoy theory:
    Lumped buoy added mass, damping and drag", section "Drag", retrieved
    25 Dec 2026):

        u_p = v_wave(p) + v_current - V
        F_p = 1/2 rho |u_p| T_p u_p

    with ``T_p`` the proportion-wet-scaled ``cd_area_tensor_m2`` and F_p
    applied at the part's ``load_point_m``; the moment is
    sum (r_p - about) x F_p. Dry parts carry no load and are named in
    ``dry_parts``. With a vanishing wave this equals
    :func:`assembly_drag_force_n` and :func:`assembly_drag_moment_nm` for the
    current alone.

    ``current_profile`` instead gives the current as it varies with depth:
    two or more points ``{"z_m", "velocity_m_s"}`` (z up from the still-water
    level, velocity [x, y, z] in the parent axes), in any order and at
    distinct depths. The current at a part is the linear interpolation, at
    the still-water z of its load point (not stretched), between the two
    points that bracket it; a part outside the profile is refused, not
    extrapolated. The current used at each part is returned in
    ``current_by_part_m_s``. Wave-current interaction is not modelled here:
    the profile is added to the wave velocity as given. Build the wave with
    :func:`doppler_airy_wave` for a uniform or profile-based Doppler shift.
    """
    current = _three_finite(current_m_s, "current_m_s")
    profile = None
    if current_profile is not None:
        if any(current):
            raise ValueError("give current_m_s or current_profile, not both")
        profile = _current_profile(current_profile)
    structure = _three_finite(structure_velocity_m_s, "structure_velocity_m_s")
    about = _three_finite(about_m, "about_m")
    by_part = _kinematics_by_part(hydro, kinematics)
    rho = float(hydro["water_density_kg_m3"])
    force, moment = [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]
    forces: dict[str, list[float]] = {}
    relative: dict[str, list[float]] = {}
    currents: dict[str, list[float]] = {}
    dry: list[str] = []
    for part in hydro["lumped_drag_parts"]:
        name, kin = part["name"], by_part[part["name"]]
        if kin is None:
            dry.append(name)
            continue
        here = current if profile is None else _profile_current(profile, kin["point_m"][2], name)
        u = [kin["velocity_m_s"][i] + here[i] - structure[i] for i in range(3)]
        speed = math.sqrt(sum(c * c for c in u))
        tensor = part["cd_area_tensor_m2"]
        f = [0.5 * rho * speed * sum(tensor[i][k] * u[k] for k in range(3)) for i in range(3)]
        r = [x - x0 for x, x0 in zip(part["load_point_m"], about)]
        for i in range(3):
            force[i] += f[i]
        moment[0] += r[1] * f[2] - r[2] * f[1]
        moment[1] += r[2] * f[0] - r[0] * f[2]
        moment[2] += r[0] * f[1] - r[1] * f[0]
        forces[name], relative[name], currents[name] = f, u, here
    return {
        "force_n": force,
        "moment_nm": moment,
        "about_m": about,
        "force_by_part_n": forces,
        "relative_velocity_by_part_m_s": relative,
        "current_by_part_m_s": currents,
        "dry_parts": dry,
        "not_established": [
            "fluid inertia load from the wave acceleration: see assembly_wave_inertia",
            "wave-current interaction: the current (uniform or profile) is added to the wave "
            "velocity as given. Apply the Doppler shift with doppler_airy_wave",
            "slam at the surface crossing, shielding between parts and the spar parts",
        ],
    }


_PROFILE_KEYS = {"z_m", "velocity_m_s"}


def _current_profile(points: Any) -> list[tuple[float, list[float]]]:
    """Check a current profile and return its points sorted from the top down."""
    if not isinstance(points, list) or len(points) < 2:
        raise ValueError("current_profile needs at least two points")
    out = []
    for i, point in enumerate(points):
        if not isinstance(point, dict) or set(point) != _PROFILE_KEYS:
            raise ValueError(f"current_profile[{i}] must have exactly the keys "
                             f"{sorted(_PROFILE_KEYS)}")
        out.append((_finite_number(point["z_m"], f"current_profile[{i}].z_m"),
                    _three_finite(point["velocity_m_s"], f"current_profile[{i}].velocity_m_s")))
    out.sort(key=lambda p: -p[0])
    for (z1, _), (z2, _) in zip(out, out[1:]):
        if z1 == z2:
            raise ValueError(f"current_profile has two points at the same depth z {z1} m")
    return out


def _profile_current(profile: list[tuple[float, list[float]]], z: float,
                     name: str) -> list[float]:
    """Linear interpolation of the current at still-water z between bracketing points."""
    for (z1, v1), (z2, v2) in zip(profile, profile[1:]):
        if z2 <= z <= z1:
            t = (z - z1) / (z2 - z1)
            return [a + t * (b - a) for a, b in zip(v1, v2)]
    raise ValueError(f"load point of {name!r} at z {z} m is outside the current profile "
                     f"({profile[-1][0]} to {profile[0][0]} m)")


def _kinematics_by_part(hydro: dict[str, Any], kinematics: dict[str, Any]) -> dict[str, Any]:
    """Check that ``kinematics`` came from :func:`assembly_wave_kinematics` for ``hydro``."""
    parent_depth = hydro.get("parent_depth_m")
    eta_by_part = hydro.get("surface_elevation_by_part") or {}
    if not math.isclose(_finite_number(hydro.get("water_depth_m"), "hydro water depth"),
                        _finite_number(kinematics.get("water_depth_m"), "kinematics water depth"),
                        rel_tol=1e-12):
        raise ValueError("kinematics water depth differs from hydro water depth")
    by_part = kinematics.get("by_part", {})
    if parent_depth is None or kinematics.get("parent") != hydro.get("parent") or set(
            by_part) != {p["name"] for p in hydro["lumped_drag_parts"]}:
        raise ValueError("kinematics do not belong to this hydro result")
    for part in hydro["lumped_drag_parts"]:
        name, kin = part["name"], by_part[part["name"]]
        if kin is None:
            if part["proportion_wet"] != 0.0:
                raise ValueError(f"kinematics do not belong to this hydro result ({name!r})")
            continue
        expected = [*part["load_point_m"][:2], part["load_point_m"][2] - float(parent_depth)]
        if (any(abs(a - b) > 1e-9 for a, b in zip(kin["point_m"], expected))
                or not abs(kin.get("snapshot_surface_elevation_m", kin["surface_elevation_m"])
                           - eta_by_part.get(name, math.nan)) <= 1e-9):
            raise ValueError(f"kinematics do not belong to this hydro result ({name!r})")
    return by_part


def _cross3(a: list[float], b: list[float]) -> list[float]:
    return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]


def assembly_wave_inertia(hydro: dict[str, Any], kinematics: dict[str, Any], *,
                          structure_acceleration_m_s2: Iterable[float] = (0.0, 0.0, 0.0),
                          about_m: Iterable[float] = (0.0, 0.0, 0.0),
                          angular_acceleration_rad_s2: Iterable[float] = (0.0, 0.0, 0.0),
                          angular_velocity_rad_s: Iterable[float] = (0.0, 0.0, 0.0),
                          ) -> dict[str, Any]:
    """Fluid inertia load of the lumped parts from the wave acceleration, N and N m (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics` and
    ``kinematics`` that of :func:`assembly_wave_kinematics` for the same
    hydro (checked: each part's point and surface elevation). In the parent
    axes, ``about_m`` is the point O, ``structure_acceleration_m_s2`` the
    acceleration a_O of the assembly at O, ``angular_acceleration_rad_s2``
    its angular acceleration alpha and ``angular_velocity_rad_s`` its angular
    velocity w, all relative to earth. The assembly is one rigid body, so the
    structure acceleration at a part's load point r_p is

        a_p = a_O + alpha x (r_p - O) + w x (w x (r_p - O))

    (with alpha = w = 0, a_O at every part, as before). For
    lumped buoys with fluid inertia given by diagonal values, each buoy axis
    carries a hydrodynamic mass M_ref (``~``: the displaced mass, volume x
    water density), an added-mass coefficient Ca and a fluid acceleration
    coefficient Cm (``~``: 1 + Ca); Cm M_ref times the fluid acceleration is
    the fluid acceleration load and Ca M_ref the added mass
    (``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``,
    "Fluid inertia specified by diagonal values"), both scaled by the
    proportion wet (Orcina, "6D buoy theory: Overview", "Proportion wet",
    retrieved 25 Dec 2026). Per wet part p:

        F_p = C_p a_wave(p) - A_p a_p

    with ``C_p`` its ``fluid_inertia_tensor_kg`` and ``A_p`` its
    ``added_mass_tensor_kg``, F_p applied at its ``load_point_m``; the
    moment is sum (r_p - about) x F_p. The second term is the added-mass
    reaction written as a load; a solver that puts the added mass in the
    virtual mass matrix instead takes all three structure motions as 0.
    The rotational added inertia moment of the parts under alpha is
    :func:`assembly_rotational_added_moment`, not included here.
    For a fixed structure with Cm = 1 + Ca, the Morison form
    PW (1 + Ca) rho V a requires M_ref = rho V on each axis, where PW is
    the wet fraction (Orcina, 6D buoy theory, lumped buoy diagonal inertia).
    Dry parts carry no load and are named in ``dry_parts``.
    """
    structure = _three_finite(structure_acceleration_m_s2, "structure_acceleration_m_s2")
    about = _three_finite(about_m, "about_m")
    alpha = _three_finite(angular_acceleration_rad_s2, "angular_acceleration_rad_s2")
    omega = _three_finite(angular_velocity_rad_s, "angular_velocity_rad_s")
    by_part = _kinematics_by_part(hydro, kinematics)
    force, moment = [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]
    forces: dict[str, list[float]] = {}
    dry: list[str] = []
    for part in hydro["lumped_drag_parts"]:
        name, kin = part["name"], by_part[part["name"]]
        if kin is None:
            dry.append(name)
            continue
        fluid = kin["acceleration_m_s2"]
        cm, ca = part["fluid_inertia_tensor_kg"], part["added_mass_tensor_kg"]
        r = [x - x0 for x, x0 in zip(part["load_point_m"], about)]
        tangential = _cross3(alpha, r)
        centripetal = _cross3(omega, _cross3(omega, r))
        local = [structure[i] + tangential[i] + centripetal[i] for i in range(3)]
        f = [sum(cm[i][k] * fluid[k] - ca[i][k] * local[k] for k in range(3))
             for i in range(3)]
        for i in range(3):
            force[i] += f[i]
        moment[0] += r[1] * f[2] - r[2] * f[1]
        moment[1] += r[2] * f[0] - r[0] * f[2]
        moment[2] += r[0] * f[1] - r[1] * f[0]
        forces[name] = f
    return {
        "force_n": force,
        "moment_nm": moment,
        "about_m": about,
        "force_by_part_n": forces,
        "dry_parts": dry,
        "method": "lumped-buoy fluid acceleration load Cm M_ref a and added mass Ca M_ref, "
                  "diagonal values, scaled by proportion wet",
        "not_established": [
            "the rotational added inertia moment of the parts under the angular acceleration: "
            "assembly_rotational_added_moment (the sea is irrotational, so there is no "
            "rotational fluid acceleration load)",
            "full-matrix fluid inertia: only the diagonal values method is read",
            "the spar parts (added-mass reference volume not held), shielding between parts "
            "and the rate of change of the wetted added mass at the surface crossing",
        ],
    }


def assembly_rotational_added_moment(hydro: dict[str, Any], *,
                                     angular_acceleration_rad_s2: Iterable[float]
                                     ) -> dict[str, Any]:
    """Rotational added inertia moment of the lumped parts, N m (#7305).

    ``hydro`` is the result of :func:`assembly_lumped_hydrodynamics` and
    ``angular_acceleration_rad_s2`` the assembly's angular acceleration
    relative to earth, parent axes. Per wet lumped part p, with T_p its
    proportion-wet-scaled ``rotational_added_inertia_tensor_kg_m2``:

        m_p = -T_p omega'

    Orcina, "6D buoy theory: Lumped buoy added mass, damping and drag",
    https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Lumpedbuoyaddedmass,dampinganddrag.htm
    (retrieved 26 Dec 2026), diagonal values: m_A = -Ca^r Delta_I omega_b',
    Delta_I = PW I_ref, with no rotational analogue of the Cm Delta_M a_f
    term (the sea is irrotational). The moment is a pure moment, so it is
    the same about any point. As with the added-mass term of
    :func:`assembly_wave_inertia`, it is the added-inertia reaction written
    as a load; a solver that puts the added inertia in the virtual mass
    matrix does not apply it as a load. Parts with a zero tensor are left
    out of ``moment_by_part_nm``.
    """
    alpha = _three_finite(angular_acceleration_rad_s2, "angular_acceleration_rad_s2")
    total = [0.0, 0.0, 0.0]
    by_part: dict[str, list[float]] = {}
    for part in hydro["lumped_drag_parts"]:
        tensor = part["rotational_added_inertia_tensor_kg_m2"]
        if not any(v != 0.0 for row in tensor for v in row):
            continue
        m = [-sum(tensor[i][k] * alpha[k] for k in range(3)) for i in range(3)]
        for i in range(3):
            total[i] += m[i]
        by_part[part["name"]] = m
    return {
        "moment_nm": total,
        "angular_acceleration_rad_s2": alpha,
        "moment_by_part_nm": by_part,
        "method": "lumped-buoy rotational added inertia -Ca^r PW I_ref omega', diagonal values",
        "not_established": [
            "the translational added-mass load of each part from the assembly's angular "
            "acceleration (alpha x r at its load point): assembly_wave_inertia "
            "(angular_acceleration_rad_s2), not included here",
            "full-matrix fluid inertia: only the diagonal values method is read",
            "the spar parts (added-mass reference volume not held)",
        ],
    }


_IDENTITY = [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]


def _single_turn(axis: int, angle_deg: float) -> list[list[float]]:
    """Right-hand rotation matrix for a turn of ``angle_deg`` about axis ``axis``."""
    rotation = [row[:] for row in _IDENTITY]
    if angle_deg != 0.0:
        angle = math.radians(angle_deg)
        i, j = (axis + 1) % 3, (axis + 2) % 3
        c, s = math.cos(angle), math.sin(angle)
        rotation[i][i], rotation[i][j], rotation[j][i], rotation[j][j] = c, -s, s, c
    return rotation


def _matmul(a: list[list[float]], b: list[list[float]]) -> list[list[float]]:
    return [[sum(a[i][k] * b[k][j] for k in range(3)) for j in range(3)] for i in range(3)]


def _axis_rotation(attitude_deg: list[float]) -> list[list[float]]:
    """Rotation matrix from buoy axes to parent axes for an OrcaFlex attitude.

    OrcaFlex applies rotation 1 about Bx, rotation 2 about the new By and
    rotation 3 about the new (final) Bz, starting from the connection axes
    (``docs/domains/orcaflex/reference/6d-buoys-common-data.md``, "Initial
    position and attitude"). Successive turns about the turned axes compose
    as R = Rx(r1) Ry(r2) Rz(r3); the columns of R are the buoy axes in the
    parent axes, and a vector given in buoy axes is R v in the parent axes.
    """
    rotation = [row[:] for row in _IDENTITY]
    for axis, angle in enumerate(attitude_deg):
        rotation = _matmul(rotation, _single_turn(axis, float(angle)))
    return rotation


def _turned_tensor(rotation: list[list[float]], tensor: list[list[float]]) -> list[list[float]]:
    """R T R^T for 3 x 3 nested lists."""
    return [[sum(rotation[i][k] * tensor[k][m] * rotation[j][m]
                 for k in range(3) for m in range(3)) for j in range(3)] for i in range(3)]


def _turned_offset(position: list[float], attitude_deg: list[float],
                   local: list[float]) -> list[float]:
    """``position`` plus ``local`` (buoy axes) turned into the parent axes."""
    rotation = _axis_rotation(attitude_deg)
    return [p + sum(rotation[i][k] * local[k] for k in range(3))
            for i, p in enumerate(position)]


def load_lift_structures(directory: str | Path = DATABASE_DIR, *,
                         allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema or citations fail.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != DATABASE:
            raise CatalogueValidationError("schema database does not match request")
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"),
                          object_pairs_hook=_unique_pairs)
        sources = yaml.load((directory / "sources.yml").read_text(encoding="utf-8"),
                            Loader=_UniqueSafeLoader)
        _finite(data)
        Draft202012Validator(schema).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]}).validate(sources)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (OSError, ValueError, TypeError, KeyError, RecursionError,
            yaml.YAMLError, SchemaError):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None
    citations = sources["citations"]
    seen: set[str] = set()
    used: set[str] = set()
    result = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        synthetic = citation["source_class"] == "synthetic_fixture"
        if synthetic != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if synthetic and not allow_synthetic:
            raise CatalogueValidationError("synthetic rows require explicit opt-in")
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _rho(row: dict[str, Any]) -> float:
    return row["source_environment"]["water_density_kg_m3"]


def submerged_weight_n(row: dict[str, Any]) -> float:
    """Weight in water when fully submerged, (M - rho V) g, N."""
    mass = validate.non_negative("mass_kg", row["mass_kg"])
    return (mass - _rho(row) * row["displaced_volume_m3"]) * STANDARD_GRAVITY


#: Ends of a spar stack that can enter the water first (#7305), by the
#: OrcaFlex numbering: cylinders are numbered backwards along the stack axis,
#: so the first cylinder listed is at the top of the stack and the last listed
#: sits at ``StackBaseCentre``, the lowest local z.
IMMERSED_FROM = ("stack_base", "stack_top")

_CYLINDER_FIELDS = ("outer_diameter_m", "inner_diameter_m", "length_m")


def _stack_from_base(row: dict[str, Any]) -> list[tuple[float, float, float]]:
    """(OD, ID, L) of each cylinder of a spar row, from the stack base upward."""
    cylinders = row.get("cylinders")
    if not isinstance(cylinders, (list, tuple)) or not cylinders:
        raise ValueError(f"{row.get('id')}: partial immersion needs a cylinder stack (spar row)")
    stack = []
    for index, cyl in enumerate(cylinders):
        if not isinstance(cyl, dict) or any(k not in cyl for k in _CYLINDER_FIELDS):
            raise ValueError(f"cylinder {index} needs {_CYLINDER_FIELDS}, got {cyl!r}")
        od = validate.positive(f"cylinder {index} outer_diameter_m", cyl["outer_diameter_m"])
        inner = validate.in_range(f"cylinder {index} inner_diameter_m", cyl["inner_diameter_m"], 0.0, od)
        length = validate.positive(f"cylinder {index} length_m", cyl["length_m"])
        stack.append((od, inner, length))
    # OrcaFlex lists the top cylinder first; the stack base is the last listed.
    return stack[::-1]


def submerged_volume_m3(row: dict[str, Any], immersion_m: float, *,
                        immersed_from: str) -> float:
    """Displaced volume of a spar-stack row immersed ``immersion_m`` along its axis, m3.

    For splash-zone hand checks (#7305). The stack axis is taken vertical and
    the water surface flat; ``immersed_from`` names the end that is lowest.
    OrcaFlex numbers spar cylinders backwards along the axis, so
    ``"stack_base"`` is the end at ``StackBaseCentre``, the last cylinder
    listed (for F07, the open end of the bucket), and ``"stack_top"`` is the
    first cylinder listed (for F07, the 0.05 m top cap). It has no default:
    the lowering orientation is a caller input. Each cylinder contributes
    pi/4 (OD^2 - ID^2) times its immersed length, the same wall-and-cap
    volume as the fully submerged row. Lumped rows (no cylinder stack) are
    refused.

    Accepted domain: ``immersion_m`` a finite real >= 0 (above the stack
    height the whole stack is wet); ``immersed_from`` exactly one of
    :data:`IMMERSED_FROM`; each cylinder with a finite OD > 0, ID in [0, OD]
    and L > 0. Booleans, NaN, None, complex, timedelta, datetime, masked
    entries and text numbers are refused (``digitalmodel.common.validate``).
    """
    stack = _stack_from_base(row)
    if not isinstance(immersed_from, str) or immersed_from not in IMMERSED_FROM:
        raise ValueError(f"immersed_from must be one of {IMMERSED_FROM}, got {immersed_from!r}")
    h = validate.non_negative("immersion_m", immersion_m)
    order = stack if immersed_from == "stack_base" else stack[::-1]
    volume = 0.0
    start = 0.0
    for od, inner, length in order:
        wet = min(max(h - start, 0.0), length)
        volume += math.pi / 4.0 * (od**2 - inner**2) * wet
        start += length
    return volume


def submerged_weight_at_immersion_n(row: dict[str, Any], immersion_m: float, *,
                                    immersed_from: str) -> float:
    """Weight in water of a spar-stack row at a partial immersion, (M - rho V(h)) g, N.

    Static only: no slam, no water exit, no trapped-water or child-buoy force
    (#7305). Equals the dry weight at 0 and :func:`submerged_weight_n` once the
    whole stack is immersed. Accepted domain: as :func:`submerged_volume_m3`,
    plus ``mass_kg`` a finite real >= 0 and the source water density a finite
    real > 0.
    """
    volume = submerged_volume_m3(row, immersion_m, immersed_from=immersed_from)
    mass = validate.non_negative("mass_kg", row.get("mass_kg"))
    env = row.get("source_environment")
    rho = validate.positive("water_density_kg_m3",
                            env.get("water_density_kg_m3") if isinstance(env, dict) else None)
    return (mass - rho * volume) * STANDARD_GRAVITY


def added_mass_kg(row: dict[str, Any]) -> list[float] | None:
    """Added mass Ca times reference mass (default rho V) on each local axis, kg.

    ``None`` for a row without lumped coefficients (a spar buoy).
    """
    if row["added_mass_coefficient"] is None:
        return None
    displaced = _rho(row) * row["displaced_volume_m3"]
    references = row.get("hydrodynamic_mass_kg", (None, None, None))
    return [ca * (displaced if mass is None else mass)
            for ca, mass in zip(row["added_mass_coefficient"], references, strict=True)]


def drag_force_n(row: dict[str, Any], velocity_m_s: Iterable[float]) -> list[float]:
    """Drag on each local axis for one relative velocity, fully submerged, N (#7305).

    ``velocity_m_s`` is the fluid velocity relative to the structure in its
    local axes. Each nonzero drag component has the sign of the corresponding
    relative velocity component. The resultant need not be parallel to the
    flow. The public OrcaFlex theory pages give the following forms.

    - lumped row: ``0.5 rho Cd_i A_i v_i |v|``, with ``|v|`` the whole speed
      ("6D buoy theory: Lumped buoy added mass, damping and drag", Drag);
    - spar row (with ``cylinders``), cross-flow: ``0.5 rho Cdn An v_i |v_n|``
      on x and y, ``v_n`` the component normal to the stack axis, and
      ``0.5 rho Cda Aa v_z |v_z|`` on z ("6D buoy theory: Spar buoy and towed
      fish drag", Drag forces).

    For flow along one axis both reduce to ``0.5 rho Cd A v|v|``.
    """
    velocity = list(velocity_m_s)
    if len(velocity) != 3 or not all(
            isinstance(v, (int, float)) and not isinstance(v, bool) and math.isfinite(v)
            for v in velocity):
        raise ValueError("velocity_m_s must be three finite values")
    rho = _rho(row)
    if "cylinders" in row:
        normal = math.hypot(velocity[0], velocity[1])
        speeds = [normal, normal, abs(velocity[2])]
    else:
        speeds = [math.sqrt(sum(v * v for v in velocity))] * 3
    return [0.5 * rho * cd * area * v * speed
            for cd, area, v, speed in zip(row["drag_coefficient"], row["drag_area_m2"],
                                          velocity, speeds)]


def lumped_proportion_wet(row: dict[str, Any], centre_of_volume_depth_m: float) -> float:
    """Proportion wet of a lumped row, PW = h_wet / h, dimensionless (#7305).

    ``centre_of_volume_depth_m`` is the depth of the row's centre of volume
    below the water surface, m, negative above it. After the public OrcaFlex
    theory page (Orcina, "6D buoy theory: Overview", section "Proportion
    wet", https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Overview.htm,
    retrieved 25 Dec 2026): h_wet = h/2 + depth, held to 0 <= h_wet <= h,
    with h the buoy height of the row. The buoy is treated as a cylinder of
    that height whose axis stays normal to a flat water surface. Spar rows
    (with ``cylinders``) are refused: their wetted volume is
    :func:`submerged_volume_m3`.
    """
    if "cylinders" in row:
        raise ValueError(f"{row.get('id')}: proportion wet by buoy height applies to lumped rows only; "
                         "use submerged_volume_m3 for a spar row")
    depth = centre_of_volume_depth_m
    if isinstance(depth, bool) or not isinstance(depth, (int, float)) or not math.isfinite(depth):
        raise ValueError(f"centre_of_volume_depth_m must be a finite number, got {depth!r}")
    height = row["height_m"]
    if not (isinstance(height, (int, float)) and math.isfinite(height) and height > 0.0):
        raise ValueError(f"{row.get('id')}: buoy height must be positive, got {height!r}")
    wetted = min(max(0.5 * height + float(depth), 0.0), height)
    return wetted / height


def lumped_loads_at_depth(row: dict[str, Any], centre_of_volume_depth_m: float,
                          velocity_m_s: Iterable[float]) -> dict[str, Any]:
    """Static and hydrodynamic loads of a lumped row at one immersion, scaled by proportion wet (#7305).

    With PW from :func:`lumped_proportion_wet` and the public OrcaFlex theory
    pages (Orcina, retrieved 25 Dec 2026):

    - wetted volume PW V and buoyancy rho g PW V ("6D buoy theory: Overview",
      "Proportion wet" and "Buoyancy");
    - weight in water (M - rho PW V) g;
    - added mass PW Ca M_ref on each local axis: the instantaneous reference
      mass is PW M_ref ("6D buoy theory: Lumped buoy added mass, damping and
      drag", "Added mass");
    - drag PW x :func:`drag_force_n`: the factor p is PW for hydrodynamics
      (same page, "Drag").

    Static, flat surface: no slam, no wave-surface elevation, no water-exit
    or trapped-water force, and no free-surface roll or pitch stiffness,
    which the theory page states the lumped model does not give.
    """
    pw = lumped_proportion_wet(row, centre_of_volume_depth_m)
    rho = _rho(row)
    wetted = pw * row["displaced_volume_m3"]
    full_added = added_mass_kg(row)
    return {
        "proportion_wet": pw,
        "wetted_volume_m3": wetted,
        "buoyancy_n": rho * STANDARD_GRAVITY * wetted,
        "weight_in_water_n": (row["mass_kg"] - rho * wetted) * STANDARD_GRAVITY,
        "added_mass_kg": None if full_added is None else [pw * m for m in full_added],
        "drag_force_n": [pw * f for f in drag_force_n(row, velocity_m_s)],
        "basis": "OrcaFlex lumped-buoy proportion wet on the buoy height, flat surface, static",
        "not_established": [
            "slam force on water entry and exit: not computed (static, flat surface)",
            "wave-surface elevation at the buoy: the surface is taken flat",
            "trapped-water and water-exit forces",
        ],
    }


def _depths(values: Iterable[float]) -> list[float]:
    """Lowering depths, each checked with ``validate.non_negative``; -0.0 is read as 0.0.

    Two depths that are equal, or whose case-id tags would be equal, are
    refused (``ValueError``).
    """
    if isinstance(values, (str, bytes)):
        raise TypeError(f"lowering_depths_m must be a sequence of numbers, got {values!r}")
    depths = [validate.non_negative(f"lowering_depths_m[{index}]", value) + 0.0
              for index, value in enumerate(values)]
    if not depths:
        raise ValueError("lowering_depths_m must not be empty")
    if len(set(depths)) != len(depths) or len({_tag(d) for d in depths}) != len(depths):
        raise ValueError("lowering_depths_m must be unique")
    return depths


def _sea(sea_state: dict[str, Any], row: dict[str, Any]) -> tuple[dict[str, Any], str]:
    if sea_state["name"] == "source":
        return row["source_environment"]["sea_state"], f"{row['status']}: row source environment"
    if sea_state.get("type") != "jonswap":
        raise ValueError("parametric sea states are JONSWAP with hs_m and tp_s")
    hs, tp = (validate.positive(f"sea state {sea_state['name']!r} {key}", sea_state.get(key))
              for key in ("hs_m", "tp_s"))
    direction = row["source_environment"]["sea_state"]["direction_deg"]
    return ({"type": "jonswap", "hs_m": hs, "tp_s": tp, "direction_deg": direction},
            "parametric input, not site data")


def _tag(value: float) -> str:
    """Case-id tag of a depth: ``:g`` text when it reads back exactly, else ``repr``.

    ``repr`` is the shortest text that reads back as the same float, so two
    different depths never share a tag (``:g`` alone keeps 6 significant
    figures: 1.0000001 and 1.0000002 were both "1"). -0.0 is written as 0.0.
    "." is written "p" and "-" (an exponent sign) "m": 20.0 -> "20",
    1.5 -> "1p5", 1.0000001 -> "1p0000001", 1e-07 -> "1em07".
    """
    value = float(value) + 0.0
    text = f"{value:g}"
    if float(text) != value:
        text = repr(value)
    return text.replace(".", "p").replace("-", "m")


def expand_cases(rows: list[dict[str, Any]], *, sea_states: list[dict[str, Any]],
                 lowering_depths_m: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x sea states x lowering depths into neutral case specs.

    ``sea_states`` items have a ``name``; ``source`` takes the row's own sea
    state, any other is ``type: jonswap`` with ``hs_m`` and ``tp_s`` in the
    row's wave direction. A lowering depth is the depth of the structure
    origin below the mean water level, at most the row's water depth.

    Accepted domain, each value checked with ``digitalmodel.common.validate``:
    - ``rows``: catalogue rows as :func:`load_lift_structures` returns them;
      ``water_depth_m`` is checked with ``validate.positive``;
    - ``sea_states``: a non-empty list of dicts with unique ``name``; for a
      parametric state ``hs_m`` and ``tp_s`` are ``validate.positive``;
    - ``lowering_depths_m``: a non-empty iterable of ``validate.non_negative``
      values, Python or NumPy real (NumPy integers included), unique after
      -0.0 is read as 0.0, with unique case-id tags.
    Booleans, NumPy booleans, masked entries, NaN, infinity, None, complex,
    ``timedelta``, ``datetime``, ``np.timedelta64``, ``np.datetime64`` and
    text are refused with ``TypeError`` or ``ValueError``.
    """
    depths = _depths(lowering_depths_m)
    if not sea_states:
        raise ValueError("sea_states must not be empty")
    names = [sea_state["name"] for sea_state in sea_states]
    if len(set(names)) != len(names):
        raise ValueError("sea state names must be unique")
    cases = []
    for row in rows:
        if max(depths) > validate.positive(f"{row.get('id')} water_depth_m", row["water_depth_m"]):
            raise ValueError("a lowering depth exceeds the row's water depth")
        env = row["source_environment"]
        added = added_mass_kg(row)
        not_lumped = ("not established: the reference volume of a spar-buoy cylinder's "
                      "added-mass coefficient is not held in the repository")
        checks = {"submerged_weight_n": submerged_weight_n(row),
                  "weight_in_air_n": row["mass_kg"] * STANDARD_GRAVITY,
                  "added_mass_kg": added if added is not None else not_lumped,
                  "drag_per_velocity_squared_n_s2_m2": [
                      drag_force_n(row, [1.0 if k == axis else 0.0 for k in range(3)])[axis]
                      for axis in range(3)],
                  "basis": "fully submerged, local axes, no dynamics"}
        for sea_state in sea_states:
            sea, sea_source = _sea(sea_state, row)
            for depth in depths:
                cases.append({
                    "case_id": f"{row['id']}_{sea_state['name']}_d{_tag(depth)}",
                    "geometry": {"type": "lifted_structure", "structure": row["structure"],
                                 "height_m": row["height_m"],
                                 "initial_attitude_deg": list(row["initial_attitude_deg"]),
                                 "centre_of_mass_m": list(row["centre_of_mass_m"]),
                                 "centre_of_volume_m": list(row["centre_of_volume_m"])},
                    "materials": {"mass_kg": row["mass_kg"],
                                  "displaced_volume_m3": row["displaced_volume_m3"],
                                  "moments_of_inertia_kg_m2": list(row["moments_of_inertia_kg_m2"])},
                    "hydrodynamics": {"drag_area_m2": list(row["drag_area_m2"]),
                                      "drag_coefficient": list(row["drag_coefficient"]),
                                      "added_mass_coefficient": list(row["added_mass_coefficient"])
                                      if row["added_mass_coefficient"] is not None
                                      else not_lumped,
                                      "slam_area_m2": row["slam_area_m2"]
                                      if row["slam_area_m2"] is not None
                                      else "not established: not given in the source",
                                      **{f"slam_coefficient_{end}": row[f"slam_coefficient_{end}"]
                                         if row.get(f"slam_coefficient_{end}") is not None
                                         else "not established: the source attaches no "
                                              "separate slam buoy to the structure"
                                         for end in ("entry", "exit")},
                                      "cylinders": deepcopy(row.get("cylinders", [])),
                                      "child_buoys": deepcopy(row.get("child_buoys", [])),
                                      "axes": "structure local"},
                    "environment": {"water_depth_m": row["water_depth_m"],
                                    "water_density_kg_m3": env["water_density_kg_m3"],
                                    "sea_state": deepcopy(sea), "sea_state_source": sea_source,
                                    "current": deepcopy(env["current"]),
                                    "current_source": f"{row['status']}: row source environment"},
                    "soil": "not included: lowering only, no landing",
                    "load_case": {"type": "lowering", "sea_state": sea_state["name"],
                                  "depth_m": depth, "depth_source": "parametric input"},
                    "hand_checks": deepcopy(checks),
                    "sources": {"row_id": row["id"], "status": row["status"],
                                "citation_id": row["citation_id"], "source_dir": row["source_dir"],
                                "buoy_name": row["buoy_name"], "gaps": list(row["gaps"])},
                })
    return cases
