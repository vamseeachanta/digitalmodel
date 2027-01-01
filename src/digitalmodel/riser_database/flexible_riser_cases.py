"""Flexible riser configurations: cited catalogue, neutral case specs, OrcaFlex bridge.

The catalogue in ``data/flexible_riser_configurations/`` holds flexible riser
configurations read from public examples, one citation per row. The first
rows are the public OrcaFlex examples A01 (Orcina): free-hanging catenary,
lazy wave, steep wave and pliant wave risers in 100 m of water, and A02:
lazy-S and steep-S risers on a mid-water arch, held as converted copies in
``docs/domains/orcaflex/examples/modular/A01/`` and ``A02/``. ``extract_row`` reads a
row back from those files (SI units, converted from te, kN and kN.m2 to kg,
N and N.m2), and a test keeps each catalogue row equal to its extraction.

``expand_cases`` turns rows x regular waves x mean vessel offsets into
solver-neutral case specs that carry the minimum bend radius and allowable
tension criteria inputs. ``to_modular_spec`` writes one as a
``ProjectInputSpec`` dictionary for the OrcaFlex modular generator riser
builders. Nothing is run in a licensed solver.

Limits:
- Normal drag is a number, or the first (subcritical) value of the example's
  Reynolds-number drag table. Where the example computes drag on a diameter
  other than the line OD, the bridge scales normal and axial Cd by their
  respective drag diameter / OD to preserve force per unit length.
- Stress OD and ID are forwarded as written; a null one means the line's own
  OD or ID (OrcaFlex default). ``to_modular_spec`` refuses an effective
  stress OD that is not finite and positive, a stress ID that is not finite
  and non-negative, and a stress ID at or above the stress OD.
- The lazy-S row (A02 Lazy S simple) carries its mid-water arch as cited
  data: 6D buoy mass, volume and position, the clamp and its arclengths. The
  bridge refuses it, because it builds no 6D buoy, constraint, bridle or
  tether; the arch's tethers and bridles are not catalogued.
- The pliant-wave row (A01 Pliant wave riser, line '10" Pliant Simple')
  carries its seabed tether as cited data: the link from the anchor to the
  line, its unstretched length and stiffness, and the clamp clump attachment
  at the tether arclength. The bridge writes them as a riser link, a clump
  type and one clump attachment. The tether anchor z, like ``end_b``
  position z of an anchored line, is a height above the seabed (OrcaFlex
  measures an anchored connection from the seabed), not a global z. The
  clump is read only with y = ``~`` (same as x), 'Line axes' and no Offset,
  the only form the bridge writes; any other clump is refused.
- The detailed pliant-wave row (same example, lines '10" Pliant Detailed Up'
  and 'Dn') holds the upper line from the host to the 6D spar buoy 'Clamp',
  ``lower_line`` from the clamp to the seabed anchor, the clamp's mass,
  inertia and cylinder in ``clamp_buoy`` and the tether line 'Tether Pliant
  Detailed' from the anchor to the clamp in ``tether_line``. The bridge
  refuses it: it builds no 6D buoy or tether line.
- The steep-S row (A02 Steep S, lines '10" upper East' and '10" lower
  East') holds two lines joined at the 6D buoy 'Arch': the row's line runs
  from the host to the buoy (``end_b`` in the buoy frame) and
  ``lower_line`` from the buoy to the seabed anchor, with the buoy's mass,
  volume, position, attitude, height, centres of mass and volume, inertia, drag areas
  and translational drag and added-mass coefficients in ``arch_buoy``. A
  second row holds the West pair ('10" upper West', '10" lower West') on the
  same arch; its two lines meet the buoy 0.051 m apart in the example.
  ``arch_moorings`` holds the arch's chain: the bridles from the buoy to the
  free End A of each tether, the tethers from there to the seabed anchor and
  their one line type, with its normal and axial drag diameters. The
  umbilical pair on the arch is in ``data/umbilicals``. The bridge writes
  both rows as the free 6D lumped buoy, the upper and lower lines, the
  tethers (free End A, anchored End B) and the bridles (buoy to the tether's
  End A); ``ARCH_BRIDGE_GAPS`` names what the written model does not carry.
- The pliant-S rows (A02 Pliant S, East and West pairs) have the same two-line
  layout on the 6D buoy 'Arch'; each lower line also carries its seabed
  tether (``lower_line.tether``, from 11_links.yml, no clamp), and the same
  ``arch_buoy`` and ``arch_moorings`` fields. The bridge writes them as the
  steep-S arch model plus that tether as a riser link from the anchor to the
  lower line, at the held arclength from the held end.
- The steep wave base is a drawing shape in the example; the bridge anchors
  End B at the base height. Bend stiffeners are not carried.
- Waves other than a row's own and vessel offsets are parametric inputs, not
  site data. Touchdown soil is linear elastic stiffness only; soil type is
  not established.
"""

from __future__ import annotations

import json
import math
import os
import re
from pathlib import Path
from typing import Any, Iterable

import numpy as np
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

DATABASE = "flexible_riser_configurations"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

_CONNECTION = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
               "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
               "ConnectionzRelativeTo")
_SECTIONS = "LineType, Length, TargetSegmentLength"
# Largest buoy-frame x or y gap (m) between an upper line's End B and its
# lower line's End A. The cited pairs differ by at most 5.3e-17 m (A01
# pliant-wave detailed, export rounding); the A02 East and West points are
# 4 m apart.
_PAIR_XY_TOL_M = 1e-6


class _IncludeLoader(_UniqueSafeLoader):
    """Keep YAML 1.1 base-60 and underscored tokens as text for validation."""


def _include_number(loader: _IncludeLoader, node: yaml.ScalarNode) -> object:
    token = node.value
    if ":" in token or "_" in token:
        return token
    if node.tag == "tag:yaml.org,2002:int":
        # OrcaFlex decimal lengths with leading zeros are not octal.
        return int(token, 10) if re.fullmatch(r"[-+]?[0-9]+", token) else token
    return loader.construct_yaml_float(node)


_IncludeLoader.add_constructor("tag:yaml.org,2002:int", _include_number)
_IncludeLoader.add_constructor("tag:yaml.org,2002:float", _include_number)


def _include(source_dir: Path, name: str) -> Any:
    return yaml.load((source_dir / "includes" / name).read_text(encoding="utf-8"),
                     Loader=_IncludeLoader)


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    """Find a nonblank text name in a list of YAML records, skipping unnamed records."""
    if not isinstance(name, str) or not name.strip():
        raise ValueError("extract_row requires a nonblank reference name")
    if not isinstance(items, list) or not all(isinstance(item, dict) for item in items):
        raise TypeError("extract_row items must be a list of records")
    for item in items:
        candidate = item.get("Name")
        if isinstance(candidate, str) and candidate == name:
            return item
    raise ValueError(f"extract_row: no record named {name!r}")


def _normal_cd(line_type: dict[str, Any], tables: dict[str, list]) -> float:
    value = line_type["Cd"][0]
    if isinstance(value, str):
        return float(tables[value][0][1])
    return float(value)


_END_STIFFNESS = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"


def _end_stiffness(line: dict[str, Any], index: int) -> float | str:
    """End bending stiffness (N.m/rad, or ``infinite``) of connection ``index``.

    Read only where y is blank (``~``, the same as x).
    """
    x, y = line[_END_STIFFNESS][index]
    if y is not None:
        raise ValueError("extract_row reads an end bending stiffness with y = ~ only")
    if x == "Infinity":
        return "infinite"
    if isinstance(x, bool) or not isinstance(x, (int, float)):
        raise ValueError(f"extract_row reads a numeric or Infinity end stiffness, got {x!r}")
    return float(x) * 1000.0


def extract_row(source_dir: str | Path, line_name: str, *,
                lower_line_name: str | None = None) -> dict[str, Any]:
    """Read the catalogue fields of one example line, in SI units.

    Returns the fields that the catalogue row must equal: water depth, line
    types used by the line, sections, end connections, contents, seabed and
    the example's own wave. Only Dean stream waves and lines ending at an
    anchor or a named 6D buoy are supported.

    A line whose End B is on a 6D buoy (the upper line of a steep-S riser)
    needs ``lower_line_name``: the line from that buoy to the seabed. The
    row then also holds ``arch_buoy`` and ``lower_line``; ``end_b`` is the
    upper line's End B in the buoy frame.

    Accepted inputs: ``source_dir`` a non-empty ``str`` or ``os.PathLike``;
    ``line_name`` a non-empty ``str`` naming a line in the example;
    ``lower_line_name`` ``None`` (no lower line) or a non-empty ``str``
    naming a line in the example. Anything else (a boolean, a number of any
    kind including NumPy integers and ``np.timedelta64``, NaN, a datetime,
    a complex value, bytes) is refused with TypeError, and an empty or
    unknown name with ValueError.

    Axial Cd, Ca, drag diameter and both stress diameters accept YAML 1.2
    decimal and exponent notation. All supplied values must be finite.
    Cd and Ca must be non-negative. The axial drag diameter must be
    positive and defaults to OD when null or absent. Stress OD and ID
    may be null. Otherwise OD must be positive and ID non-negative.
    All diameters are in metres.

    This extractor supports pairs whose lower End A and upper End B meet
    the same buoy at the same buoy-frame x and y (within ``_PAIR_XY_TOL_M``).
    The z coordinates can differ. The cited A02 Steep S West
    pair meets the buoy at z 0.178 and 0.127, 0.051 m apart. Both
    pairs of x and y coordinates must be finite (``validate.finite_values``).
    A02 Lazy S detailed groups both north lines in the same riser set
    (01_general.yml). Their connections are 1 m apart along the arch gutter
    (x -0.5 and +0.5 m), so this geometry is unsupported.
    """
    for name, value in (("source_dir", source_dir), ("line_name", line_name),
                        ("lower_line_name", lower_line_name)):
        if name == "lower_line_name" and value is None:
            continue
        if name == "source_dir" and isinstance(value, os.PathLike):
            value = os.fspath(value)
        if not isinstance(value, str):
            raise TypeError(f"extract_row {name} must be text, got {value!r}")
        if not value.strip():
            raise ValueError(f"extract_row {name} must not be empty")
    source_dir = Path(source_dir)
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("extract_row reads SI examples only")
    env = _include(source_dir, "03_environment.yml")["Environment"]
    lines = _include(source_dir, "07_lines.yml")["Lines"]
    line_names = [item.get("Name") for item in lines]
    for name in (line_name, lower_line_name):
        if name is not None and name not in line_names:
            raise ValueError(f"extract_row: no line named {name!r} in {source_dir}")
    line = _named(lines, line_name)
    types = _include(source_dir, "05_line_types.yml")["LineTypes"]
    var = _include(source_dir, "02_var_data.yml").get("VariableData", {})
    tables = {item["Name"]: item["IndependentValue, DependentValue"]
              for item in var.get("Dragcoefficient", [])}
    vessels = _include(source_dir, "06_vessels.yml")["Vessels"]
    end_a, end_b = line[_CONNECTION]
    vessel = _named(vessels, end_a[0])
    buoys = {b["Name"]: b for b in (_include(source_dir, "08_buoys.yml")["6DBuoys"]
                                    if (source_dir / "includes" / "08_buoys.yml").exists()
                                    else [])}
    lower = None
    if end_b[0] in buoys:
        if lower_line_name is None:
            raise ValueError(f"End B of {line_name!r} is on 6D buoy {end_b[0]!r}: "
                             "give lower_line_name, the line from that buoy to the seabed")
        lower = _named(lines, lower_line_name)
        lower_a, lower_b = lower[_CONNECTION]
        if lower_a[0] != end_b[0]:
            raise ValueError(f"End A of {lower_line_name!r} is not on the same buoy "
                             f"{end_b[0]!r} as End B of {line_name!r}")
        upper_xy = validate.finite_values(f"End B x, y of {line_name!r}", end_b[1:3])
        lower_xy = validate.finite_values(f"End A x, y of {lower_line_name!r}", lower_a[1:3])
        gap = float(np.max(np.abs(upper_xy - lower_xy)))
        if gap > _PAIR_XY_TOL_M:
            raise ValueError(
                f"End A of {lower_line_name!r} at buoy-frame x, y {lower_xy.tolist()} is not "
                f"where End B of {line_name!r} meets buoy {end_b[0]!r} "
                f"({upper_xy.tolist()}): unsupported connection geometry")
        if lower_b[0] != "Anchored":
            raise ValueError(f"End B of {lower_line_name!r} must be anchored")
    elif lower_line_name is not None:
        raise ValueError(f"End B of {line_name!r} is not on a 6D buoy: "
                         "lower_line_name applies to a line ending on a buoy only")
    elif end_b[0] != "Anchored":
        raise ValueError(f"End B of {line_name!r} must be anchored or on a 6D buoy")

    used: list[str] = []
    for item in [line] + ([lower] if lower is not None else []):
        for name, _length, _segment in item[_SECTIONS]:
            if name not in used:
                used.append(name)
    line_types = {}
    for name in used:
        lt = _named(types, name)
        drag_d = lt.get("NormalDragLiftDiameter")
        axial_d = lt.get("AxialDragLiftDiameter")
        stress_od = _yaml12(lt.get("StressOD"))
        stress_id = _yaml12(lt.get("StressID"))
        line_types[name] = {
            "outer_diameter_m": float(lt["OD"]),
            "inner_diameter_m": float(lt["ID"]),
            "mass_per_length_kg_m": float(lt["MassPerUnitLength"]) * 1000.0,
            "axial_stiffness_n": float(lt["EA"]) * 1000.0,
            "bending_stiffness_nm2": float(lt["EI"][0]) * 1000.0,
            "torsional_stiffness_nm2": float(lt["GJ"]) * 1000.0,
            "minimum_bend_radius_m": (None if lt["MinRadius"][0] is None
                                      else float(lt["MinRadius"][0])),
            "allowable_tension_n": (None if lt.get("AllowableTension") is None
                                    else float(lt["AllowableTension"]) * 1000.0),
            "normal_drag_coefficient": _normal_cd(lt, tables),
            "drag_diameter_m": float(drag_d) if drag_d is not None else float(lt["OD"]),
            "normal_added_mass_coefficient": float(lt["Ca"][0]),
            "axial_drag_coefficient": validate.non_negative(
                "axial Cd", _yaml12(lt["Cd"][2])),
            "axial_drag_diameter_m": validate.positive(
                "axial drag diameter", _yaml12(lt["OD"] if axial_d is None else axial_d)),
            "axial_added_mass_coefficient": validate.non_negative(
                "axial Ca", _yaml12(lt["Ca"][2])),
            "stress_od_m": (None if stress_od is None
                            else validate.positive("stress OD", stress_od)),
            "stress_id_m": (None if stress_id is None
                            else validate.non_negative("stress ID", stress_id)),
        }
    wave = env["WaveTrains"][0]
    if wave.get("WaveType") != "Dean stream":
        raise ValueError("extract_row requires WaveType 'Dean stream'")
    row = {
        "water_depth_m": float(env["WaterDepth"]),
        "line_types": line_types,
        "sections": [{"line_type": name, "length_m": float(length)}
                     for name, length, _segment in line[_SECTIONS]],
        "end_a": {
            "host_position_m": [float(v) for v in vessel["InitialPosition"]],
            "host_heading_deg": float(vessel["Orientation"][2]),
            "position_on_host_m": [float(v) for v in end_a[1:4]],
            "azimuth_deg": float(end_a[4]),
            "declination_deg": float(end_a[5]),
        },
        "end_b": {
            "position_m": [float(v) for v in end_b[1:4]],
            "azimuth_deg": float(end_b[4]),
            "declination_deg": float(end_b[5]),
        },
        "contents": {"density_kg_m3": float(line["ContentsDensity"]) * 1000.0,
                     "pressure_pa": float(line["ContentsPressure"]) * 1000.0},
        "seabed": {"normal_stiffness_n_m_m2": float(env["SeabedNormalStiffness"]) * 1000.0,
                   "shear_stiffness_n_m_m2": float(env["SeabedShearStiffness"]) * 1000.0,
                   "lateral_friction": float(
                       _named(types, used[0])["SeabedLateralFrictionCoefficient"])},
        "source_environment": {
            "water_density_kg_m3": float(env["Density"]) * 1000.0,
            "wave": {"type": "dean_stream", "height_m": float(wave["WaveHeight"]),
                     "period_s": float(wave["WavePeriod"]),
                     "direction_deg": float(wave["WaveDirection"])},
        },
    }
    arch = _mid_water_arch(source_dir, line)
    if arch is not None:
        row["mid_water_arch"] = arch
    if lower is not None:
        row["end_b"]["bending_stiffness_n_m_per_rad"] = _end_stiffness(line, 1)
        buoy = buoys[end_b[0]]
        if buoy.get("BuoyType") == "Spar buoy":
            row["clamp_buoy"] = _spar_clamp(buoy)
            row["tether_line"] = _tether_line(lines, types, buoy["Name"],
                                              exclude={line["Name"], lower["Name"]})
        else:
            row["arch_buoy"] = _arch_buoy(buoy)
            row["arch_moorings"] = _arch_moorings(lines, types, buoy["Name"])
        row["lower_line"] = {
            "line_name": lower["Name"],
            "sections": [{"line_type": name, "length_m": float(length)}
                         for name, length, _segment in lower[_SECTIONS]],
            "end_a": {"buoy": lower_a[0],
                      "position_on_buoy_m": [float(v) for v in lower_a[1:4]],
                      "azimuth_deg": float(lower_a[4]),
                      "declination_deg": float(lower_a[5]),
                      "bending_stiffness_n_m_per_rad": _end_stiffness(lower, 0)},
            "end_b": {"position_m": [float(v) for v in lower_b[1:4]],
                      "azimuth_deg": float(lower_b[4]),
                      "declination_deg": float(lower_b[5]),
                      "bending_stiffness_n_m_per_rad": _end_stiffness(lower, 1)},
            "contents": {"density_kg_m3": float(lower["ContentsDensity"]) * 1000.0,
                         "pressure_pa": float(lower["ContentsPressure"]) * 1000.0},
        }
        lower_tether = _lower_line_tether(source_dir, lower)
        if lower_tether is not None:
            row["lower_line"]["tether"] = lower_tether
    tether = _seabed_tether(source_dir, line)
    if tether is not None:
        row["tether"] = tether
    return row


def _arch_buoy(buoy: dict[str, Any]) -> dict[str, Any]:
    """Name, mass, volume, initial position and attitude and hydrodynamics of the arch buoy.

    Accepted domain: mass (te) and volume (m3) real, finite and positive;
    InitialPosition (m) and InitialAttitude (deg, OrcaFlex 6D buoy rotations)
    three finite reals each. A YAML 1.2 float written as text
    (``1.24215170976777e2``, ``5e-2``), which YAML 1.1 loads as a string, is
    read as its number. Booleans, NaN, None, other text, time and complex
    values are refused (``digitalmodel.common.validate``).
    """
    position = validate.finite_values("arch buoy InitialPosition",
                                     _yaml12_values(buoy.get("InitialPosition")))
    attitude = validate.finite_values("arch buoy InitialAttitude",
                                     _yaml12_values(buoy.get("InitialAttitude")))
    if position.shape != (3,) or attitude.shape != (3,):
        raise ValueError("arch buoy InitialPosition and InitialAttitude must hold three "
                         "values each")
    return {
        "buoy": buoy["Name"],
        "buoy_mass_kg": validate.positive("arch buoy Mass", _yaml12(buoy.get("Mass"))) * 1000.0,
        "buoy_volume_m3": validate.positive("arch buoy Volume", _yaml12(buoy.get("Volume"))),
        "buoy_initial_position_m": [float(v) for v in position],
        "buoy_initial_attitude_deg": [float(v) for v in attitude],
        **_arch_hydrodynamics(buoy),
    }


def _arch_hydrodynamics(buoy: dict[str, Any]) -> dict[str, Any]:
    """Height, centres, inertia and translational drag and added mass of a lumped 6D buoy.

    Moments of inertia in te.m2 are converted to kg.m2. Drag area moments,
    hydrodynamic inertia and added inertia coefficients are not read.
    """
    if buoy.get("BuoyType") != "Lumped buoy":
        raise ValueError("extract_row reads arch hydrodynamics of a lumped buoy only")
    return {
        "height_m": float(buoy["Height"]),
        "centre_of_mass_m": [float(v) for v in buoy["CentreOfMass"]],
        "centre_of_volume_m": [float(v) for v in buoy["CentreOfVolume"]],
        "moments_of_inertia_kg_m2": [float(v) * 1000.0 for v in buoy["MomentsOfInertia"]],
        "drag_area_m2": [float(v) for v in buoy["DragArea"]],
        "drag_coefficient": [float(v) for v in buoy["DragForceCoefficient"]],
        "added_mass_coefficient": [float(v) for v in buoy["AddedMassCoefficient"]],
    }


def _arch_moorings(lines: list[dict[str, Any]], types: list[dict[str, Any]],
                   buoy: str) -> dict[str, Any]:
    """Bridles from the arch buoy to the free End A of each tether, and the tethers.

    A bridle is a line with End A on ``buoy`` and End B on another line's
    End A; that line is a tether from a free End A to an anchored End B. All
    of them use one line type of one section each.

    Accepted domain of the line type (``digitalmodel.common.validate``): OD,
    mass per length, EA and both drag diameters real, finite and positive;
    EI and the normal and axial Cd and Ca real, finite and non-negative;
    section lengths real, finite and positive; tether and bridle end
    positions (m) and the tether End B azimuth and declination (deg) real and
    finite. Booleans, NaN, None, time and complex values, malformed text, a masked
    entry or a missing key are refused. A NumPy integer or float is accepted
    in any of these inputs. A YAML 1.2 float written as text
    (``252.50000000000006e3``, the held EA), which YAML 1.1 loads as a string,
    is accepted in all of them except Cd and Ca: those must be numbers, and
    any text Cd or Ca, ``"5e-2"`` included, is refused, as on main.
    """
    bridles = [item for item in lines if item[_CONNECTION][0][0] == buoy
               and len(item[_CONNECTION][1]) > 8 and item[_CONNECTION][1][8] == "End A"]
    if not bridles:
        raise ValueError(f"extract_row finds no bridle on buoy {buoy!r}")
    tether_names = list(dict.fromkeys(item[_CONNECTION][1][0] for item in bridles))
    tethers = [_named(lines, name) for name in tether_names]
    used: set[str] = set()

    def one_section(item: dict[str, Any]) -> tuple[str, float]:
        sections = item[_SECTIONS]
        if len(sections) != 1:
            raise ValueError("extract_row reads arch mooring lines of one section only")
        ((type_name, length, _segment),) = sections
        used.add(type_name)
        return type_name, validate.positive(f"{item['Name']} section length", _yaml12(length))

    tether_rows = []
    for item in tethers:
        end_a, end_b = item[_CONNECTION]
        if end_a[0] != "Free" or end_b[0] != "Anchored":
            raise ValueError("extract_row reads arch tethers from a free End A to an "
                             "anchored End B only")
        type_name, length = one_section(item)
        tether_rows.append({
            "line_name": item["Name"], "line_type": type_name, "length_m": length,
            "end_a": {"free_position_m": [float(v) for v in validate.finite_values(
                f"{item['Name']} End A position", _yaml12_values(end_a[1:4]))]},
            "end_b": {"position_m": [float(v) for v in validate.finite_values(
                          f"{item['Name']} End B position", _yaml12_values(end_b[1:4]))],
                      "azimuth_deg": validate.finite(f"{item['Name']} End B azimuth",
                                                     _yaml12(end_b[4])),
                      "declination_deg": validate.finite(
                          f"{item['Name']} End B declination", _yaml12(end_b[5]))},
        })
    bridle_rows = []
    for item in bridles:
        end_a, end_b = item[_CONNECTION]
        type_name, length = one_section(item)
        bridle_rows.append({
            "line_name": item["Name"], "line_type": type_name, "length_m": length,
            "end_a": {"buoy": buoy, "position_on_buoy_m": [
                float(v) for v in validate.finite_values(f"{item['Name']} End A position",
                                                         _yaml12_values(end_a[1:4]))]},
            "end_b": {"line": end_b[0], "line_end": "End A"},
        })
    if len(used) != 1:
        raise ValueError("extract_row reads arch mooring lines of one line type only")
    (type_name,) = used
    lt = _named(types, type_name)
    if any(isinstance(v, str) for v in (lt["Cd"][0], lt["Cd"][2], lt["Ca"][0], lt["Ca"][2])):
        raise ValueError("extract_row reads a mooring line type with numeric Cd and Ca only")
    name = f"mooring line type {type_name!r}"
    return {
        "line_type": {
            "name": type_name,
            "outer_diameter_m": validate.positive(f"{name} OD", _yaml12(lt.get("OD"))),
            "mass_per_length_kg_m": validate.positive(
                f"{name} MassPerUnitLength", _yaml12(lt.get("MassPerUnitLength"))) * 1000.0,
            "axial_stiffness_n": validate.positive(f"{name} EA", _yaml12(lt.get("EA"))) * 1000.0,
            "bending_stiffness_nm2": validate.non_negative(
                f"{name} EI", _yaml12(lt["EI"][0])) * 1000.0,
            "normal_drag_coefficient": validate.non_negative(
                f"{name} Cd normal", _yaml12(lt["Cd"][0])),
            "axial_drag_coefficient": validate.non_negative(
                f"{name} Cd axial", _yaml12(lt["Cd"][2])),
            # Positive: the bridge scales Cd by these diameters over the OD (#8405 read).
            "normal_drag_diameter_m": validate.positive(
                f"{name} NormalDragLiftDiameter", _yaml12(lt.get("NormalDragLiftDiameter"))),
            "axial_drag_diameter_m": validate.positive(
                f"{name} AxialDragLiftDiameter", _yaml12(lt.get("AxialDragLiftDiameter"))),
            "normal_added_mass_coefficient": validate.non_negative(
                f"{name} Ca normal", _yaml12(lt["Ca"][0])),
            "axial_added_mass_coefficient": validate.non_negative(
                f"{name} Ca axial", _yaml12(lt["Ca"][2])),
        },
        "tethers": tether_rows,
        "bridles": bridle_rows,
    }


def _include_finite(name: str, value: object) -> float:
    return validate.finite(name, _yaml12(value))


def _first_entry(name: str, value: object) -> object:
    """First entry of a nonempty YAML coefficient sequence.

    A scalar (number or text), mapping or empty sequence is refused: indexing
    the text ``1.2e0`` would read ``1`` (second reader, #9417 round 2).
    """
    if not isinstance(value, list) or not value:
        raise TypeError(f"{name} must be a nonempty sequence, got {value!r}")
    return value[0]


def _spar_clamp(buoy: dict[str, Any]) -> dict[str, Any]:
    """A 6D spar buoy used as a line clamp (A01 Pliant wave riser, 'Clamp').

    Mass, inertia, centre of mass, stack base, initial position and attitude,
    and each cylinder with its drag areas and normal/axial coefficients, as
    the example gives them (te and te.m2 converted to kg and kg.m2). The
    buoy volume follows from the cylinders; it is not a field of the example.
    """
    def vector(item: dict[str, Any], key: str, scale: float = 1.0) -> list[float]:
        return [_include_finite(key, v) * scale for v in item[key]]

    cylinders = []
    for cyl in buoy["Cylinders"]:
        if cyl.get("InertiaForceCoefficient", [None, None]) != [None, None]:
            raise ValueError("extract_row reads spar cylinders with default inertia "
                             "coefficients only")
        cylinders.append({
            "outer_diameter_m": _include_finite("CylinderOuterDiameter", cyl["CylinderOuterDiameter"]),
            "inner_diameter_m": _include_finite("CylinderInnerDiameter", cyl["CylinderInnerDiameter"]),
            "length_m": _include_finite("CylinderLength", cyl["CylinderLength"]),
            "drag_area_m2": vector(cyl, "DragArea"),
            "drag_coefficient": vector(cyl, "DragForceCoefficient"),
            "added_mass_coefficient": vector(cyl, "AddedMassForceCoefficient"),
        })
    return {
        "buoy": buoy["Name"],
        "buoy_type": "spar",
        "mass_kg": _include_finite("clamp Mass", buoy["Mass"]) * 1000.0,
        "moments_of_inertia_kg_m2": vector(buoy, "MomentsOfInertia", 1000.0),
        "centre_of_mass_m": vector(buoy, "CentreOfMass"),
        "stack_base_centre_m": vector(buoy, "StackBaseCentre"),
        "initial_position_m": vector(buoy, "InitialPosition"),
        "initial_attitude_deg": vector(buoy, "InitialAttitude"),
        "cylinders": cylinders,
    }


def _tether_line(lines: list[dict[str, Any]], types: list[dict[str, Any]], buoy: str, *,
                 exclude: set[str]) -> dict[str, Any]:
    """The one line from a seabed anchor (End A) to the clamp buoy (End B)."""
    found = [item for item in lines if item["Name"] not in exclude
             and any(c[0] == buoy for c in item[_CONNECTION])]
    if len(found) != 1:
        raise ValueError(f"extract_row needs one tether line on buoy {buoy!r}")
    (tether,) = found
    end_a, end_b = tether[_CONNECTION]
    if end_a[0] != "Anchored" or end_b[0] != buoy:
        raise ValueError("extract_row reads a tether line from Anchored (End A) "
                         "to the clamp buoy (End B) only")
    sections = tether[_SECTIONS]
    if len(sections) != 1:
        raise ValueError("extract_row reads a tether line of one section only")
    ((type_name, length, _segment),) = sections
    lt = _named(types, type_name)
    return {
        "line_name": tether["Name"],
        "line_type": {
            "name": type_name,
            "outer_diameter_m": _include_finite("tether OD", lt["OD"]),
            "mass_per_length_kg_m": _include_finite("tether mass", lt["MassPerUnitLength"]) * 1000.0,
            "axial_stiffness_n": _include_finite("tether EA", lt["EA"]) * 1000.0,
            "bending_stiffness_nm2": _include_finite("tether EI", _first_entry("tether EI", lt["EI"])) * 1000.0,
            "normal_drag_coefficient": _include_finite("tether Cd", _first_entry("tether Cd", lt["Cd"])),
            "normal_added_mass_coefficient": _include_finite("tether Ca", _first_entry("tether Ca", lt["Ca"])),
        },
        "length_m": _include_finite("tether length", length),
        "end_a": {"position_m": [_include_finite("tether End A", v) for v in end_a[1:4]]},
        "end_b": {"buoy": buoy, "position_on_buoy_m": [
            _include_finite("tether End B", v) for v in end_b[1:4]]},
    }


def _lower_line_tether(source_dir: Path, lower: dict[str, Any]) -> dict[str, Any] | None:
    """The tether link from a seabed anchor to the lower line of an arch pair.

    The pliant-S lower line (A02 Pliant S) is held down near its anchor by one
    tether in 11_links.yml, measured along the line from End A or End B as the
    example gives it (``arclength_from``); the example puts no clamp on the
    line at the tether. Returns None if no link names the line.
    """
    path = source_dir / "includes" / "11_links.yml"
    if not path.exists():
        return None
    links = [link for link in _include(source_dir, "11_links.yml")["Links"]
             if any(c[0] == lower["Name"] for c in link[_LINK_CONNECTION])]
    if not links:
        return None
    if len(links) != 1:
        raise ValueError("extract_row reads one tether per lower line only")
    (link,) = links
    ends = {c[0]: c for c in link[_LINK_CONNECTION]}
    if (len(link[_LINK_CONNECTION]) != 2 or set(ends) != {"Anchored", lower["Name"]}
            or link["LinkType"] != "Tether"):
        raise ValueError("extract_row reads a tether from Anchored to the lower line only")
    if link.get("ReleaseStage") is not None:
        raise ValueError("extract_row reads a tether with a blank ReleaseStage only")
    anchor, on_line = ends["Anchored"], ends[lower["Name"]]
    if len(anchor) not in (4, 5) or (len(anchor) == 5 and anchor[4] is not None):
        raise ValueError("tether anchor needs three coordinates and a blank zRelativeTo")
    if (len(on_line) != 5 or on_line[4] not in ("End A", "End B")
            or any(_include_finite("tether offset", v) != 0 for v in on_line[1:3])):
        raise ValueError("extract_row reads a tether on the line axis from End A or End B only")
    length = math.fsum(validate.positive("lower section length", _yaml12(s[1]))
                       for s in lower[_SECTIONS])
    return {
        "link": link["Name"],
        "link_type": "tether",
        "anchor_position_m": [_include_finite("tether anchor", v) for v in anchor[1:4]],
        "line_arclength_m": validate.in_range("tether arclength", _yaml12(on_line[3]), 0, length),
        "arclength_from": on_line[4],
        "unstretched_length_m": validate.positive(
            "tether length", _yaml12(link.get("UnstretchedLength"))),
        "axial_stiffness_n": validate.positive(
            "tether stiffness", _yaml12(link.get("Stiffness"))) * 1000.0,
    }


_LINK_CONNECTION = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
_ATTACHMENTS = "AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRelativeTo"


# YAML 1.2 core-schema float text. OrcaFlex writes numbers such as
# 367.00000000000006e3, which PyYAML (YAML 1.1, exponent sign required) loads
# as text; OrcaFlex reads them as numbers. Other text (base 60, underscores,
# blanks, words) stays text, and the validate checks refuse it.
_YAML12_FLOAT = re.compile(r"[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?")


def _yaml12(value: object) -> object:
    """Read a YAML 1.2 float written as text; return anything else unchanged."""
    if isinstance(value, str) and _YAML12_FLOAT.fullmatch(value):
        return float(value)
    return value


def _yaml12_values(values: object) -> object:
    """Apply ``_yaml12`` to each entry of a YAML list; return anything else unchanged."""
    if isinstance(values, list):
        return [_yaml12(v) for v in values]
    return values


_CLUMP_KEYS = frozenset({"Name", "Mass", "Volume", "Height", "AlignWith", "Offset",
                         "DragArea", "Cd", "Ca", "Pen"})


def _seabed_tether(source_dir: Path, line: dict[str, Any]) -> dict[str, Any] | None:
    """The tether link from a seabed anchor to the line, with its clamp.

    Reads the one link in 11_links.yml whose connections are "Anchored" and
    this line (z measured from End A), and the clump attachment on the line
    at the tether arclength, with its clump type from 01_general.yml. The
    anchor coordinates are kept as the example gives them (its
    ConnectionzRelativeTo is blank). Returns None if no link names the line.

    Accepted domain (each checked with ``digitalmodel.common.validate``, so a
    boolean, NumPy boolean, masked value, NaN, None, time value, complex
    value or text in a number cell is refused; NumPy integers and floats are
    accepted):

    - anchor x and y finite; anchor z non-negative, a height above the seabed
      as OrcaFlex reads an anchored connection, with a blank zRelativeTo;
    - the on-line connection at x = y = 0 on the line axis, its z (the tether
      arclength from End A) within [0, line length], where each section
      length is positive;
    - unstretched length and stiffness positive; a blank ReleaseStage;
    - each attachment x, y and z finite; the clamp attachment at x = y = 0;
    - clump mass non-negative, volume and height positive; DragArea, Cd and
      Ca three cells each, x and z non-negative and y blank (``~``, which
      OrcaFlex reads as "same as x"); AlignWith 'Line axes'; Offset absent or
      zero; no clump field other than these and Pen.

    The bridge writes the clump with y = ``~``, 'Line axes' and no Offset,
    and the attachment at x = y = 0, so a clump or attachment outside this
    domain is refused rather than dropped (#7462 after-merge read).
    """
    path = source_dir / "includes" / "11_links.yml"
    if not path.exists():
        return None
    data = _include(source_dir, "11_links.yml")
    if not isinstance(data, dict) or not isinstance(data.get("Links"), list):
        raise ValueError("extract_row needs a Links list in 11_links.yml")
    if any(not isinstance(link, dict) or not isinstance(link.get(_LINK_CONNECTION), list)
           for link in data["Links"]):
        raise ValueError(f"extract_row needs a {_LINK_CONNECTION!r} column on every link")
    links = [link for link in data["Links"]
             if any(c[0] == line["Name"] for c in link[_LINK_CONNECTION])]
    if not links:
        return None
    if len(links) != 1:
        raise ValueError("extract_row reads one tether per line only")
    (link,) = links
    ends = {c[0]: c for c in link[_LINK_CONNECTION]}
    if (len(link[_LINK_CONNECTION]) != 2 or set(ends) != {"Anchored", line["Name"]}
            or link["LinkType"] != "Tether"):
        raise ValueError("extract_row reads a tether from Anchored to the line only")
    if link.get("ReleaseStage") is not None:
        raise ValueError("extract_row reads a tether with a blank ReleaseStage only")
    anchor, on_line = ends["Anchored"], ends[line["Name"]]
    if len(anchor) not in (4, 5) or (len(anchor) == 5 and anchor[4] is not None):
        raise ValueError("extract_row reads an anchor with a blank zRelativeTo only")
    anchor_m = [validate.finite("tether anchor x", _yaml12(anchor[1])),
                validate.finite("tether anchor y", _yaml12(anchor[2])),
                validate.non_negative("tether anchor z above the seabed", _yaml12(anchor[3]))]
    if len(on_line) != 5 or on_line[4] != "End A":
        raise ValueError("extract_row reads a tether on the line axis from End A only")
    if (validate.finite("tether line x", _yaml12(on_line[1])) != 0.0
            or validate.finite("tether line y", _yaml12(on_line[2])) != 0.0):
        raise ValueError("extract_row reads a tether on the line axis from End A only")
    length = math.fsum(validate.positive("line section length", _yaml12(s[1]))
                       for s in line[_SECTIONS])
    arclength = validate.in_range("tether arclength from End A", _yaml12(on_line[3]),
                                  0.0, math.nextafter(length, math.inf))
    unstretched = validate.positive("tether UnstretchedLength",
                                    _yaml12(link.get("UnstretchedLength")))
    stiffness = validate.positive("tether Stiffness", _yaml12(link.get("Stiffness")))
    attachments = line.get(_ATTACHMENTS) or []
    if len(attachments) != 1:
        raise ValueError("extract_row needs one clump attachment on the tethered line")
    (clamp,) = attachments
    x = validate.finite("attachment x", _yaml12(clamp[1]))
    y = validate.finite("attachment y", _yaml12(clamp[2]))
    z = validate.finite("attachment z", _yaml12(clamp[3]))
    if clamp[4] != "End A" or not math.isclose(z, arclength, abs_tol=1e-6):
        raise ValueError("extract_row needs one clump attachment at the tether arclength")
    if x != 0.0 or y != 0.0:
        raise ValueError("extract_row reads a clamp attachment at x = y = 0 only; "
                         "the bridge writes no attachment offset")
    general = _include(source_dir, "01_general.yml")
    if not isinstance(general, dict) or not isinstance(general.get("ClumpTypes"), list):
        raise ValueError("extract_row needs a ClumpTypes list in 01_general.yml")
    found = [item for item in general["ClumpTypes"] if item.get("Name") == clamp[0]]
    if len(found) != 1:
        raise ValueError(f"extract_row needs one clump type {clamp[0]!r}")
    (clump,) = found
    extra = set(clump) - _CLUMP_KEYS
    if extra:
        raise ValueError(f"extract_row does not read clump fields {sorted(extra)}")
    if clump.get("AlignWith") != "Line axes":
        raise ValueError("extract_row reads a clump aligned with 'Line axes' only; "
                         "the bridge writes no other alignment")
    if "Offset" in clump and validate.finite("clump Offset", _yaml12(clump["Offset"])) != 0.0:
        raise ValueError("extract_row reads a clump with no Offset only; "
                         "the bridge writes none")
    xz = {}
    for key in ("DragArea", "Cd", "Ca"):
        cells = clump.get(key)
        if not isinstance(cells, list) or len(cells) != 3:
            raise ValueError(f"extract_row needs three clump {key} cells (x, y, z)")
        if cells[1] is not None:
            raise ValueError(f"extract_row reads a clump {key} with y = ~ (same as x) only; "
                             "the bridge carries x and z")
        xz[key] = [validate.non_negative(f"clump {key} x", _yaml12(cells[0])),
                   validate.non_negative(f"clump {key} z", _yaml12(cells[2]))]
    return {
        "link": link["Name"],
        "link_type": "tether",
        "anchor_position_m": anchor_m,
        "line_arclength_m": arclength,
        "unstretched_length_m": unstretched,
        "axial_stiffness_n": stiffness * 1000.0,
        "clamp": {
            "clump_type": clump["Name"],
            "mass_kg": validate.non_negative("clump Mass", _yaml12(clump.get("Mass"))) * 1000.0,
            "volume_m3": validate.positive("clump Volume", _yaml12(clump.get("Volume"))),
            "height_m": validate.positive("clump Height", _yaml12(clump.get("Height"))),
            "drag_area_m2": xz["DragArea"],
            "drag_coefficient": xz["Cd"],
            "added_mass_coefficient": xz["Ca"],
            "arclength_m": z,
        },
    }


_MID_LINE = ("MidLineConnectionArclength, MidLineConnectionRelativeTo, MidLineConnection, "
             "MidLineConnectionX, MidLineConnectionY, MidLineConnectionZ, "
             "MidLineConnectionAzimuth, MidLineConnectionDeclination, MidLineConnectionGamma, "
             "MidLineConnectionReleaseStage, MidLineConnectionzRelativeTo")


def _mid_water_arch(source_dir: Path, line: dict[str, Any]) -> dict[str, Any] | None:
    """The 6D buoy arch a line is clamped to by mid-line constraint connections.

    Reads the clamp (a constraint in 10_constraints.yml whose in-frame object
    is a 6D buoy in 08_buoys.yml) and the buoy's mass, volume and initial
    position. Returns None for a line with no mid-line connection.
    """
    mids = line.get(_MID_LINE)
    if not mids:
        return None
    clamps = {m[2] for m in mids}
    if len(clamps) != 1 or any(m[1] != "End A" for m in mids):
        raise ValueError("extract_row reads one clamp measured from End A only")
    (clamp_name,) = clamps
    constraints = next(iter(_include(source_dir, "10_constraints.yml").values()))
    clamp = _named(constraints, clamp_name)
    buoy = _named(_include(source_dir, "08_buoys.yml")["6DBuoys"], clamp["InFrameConnection"])
    return {
        "buoy": buoy["Name"],
        "buoy_mass_kg": float(buoy["Mass"]) * 1000.0,
        "buoy_volume_m3": float(buoy["Volume"]),
        "buoy_initial_position_m": [float(v) for v in buoy["InitialPosition"]],
        "clamp": clamp_name,
        "clamp_position_on_buoy_m": [float(v) for v in clamp["InFrameInitialPosition"]],
        "clamp_arclengths_m": [float(m[0]) for m in mids],
    }


def load_flexible_rows(directory: str | Path = DATABASE_DIR, *,
                       allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema, references or citations fail.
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
        lower = row.get("lower_line", {})
        if "tether" in lower:
            length = math.fsum(s["length_m"] for s in lower["sections"])
            if lower["tether"]["line_arclength_m"] > length:
                raise CatalogueValidationError("tether arclength exceeds lower line length")
        for section in row["sections"] + lower.get("sections", []):
            if section["line_type"] not in row["line_types"]:
                raise CatalogueValidationError("section names an undefined line type")
        for props in row["line_types"].values():
            if props["inner_diameter_m"] >= props["outer_diameter_m"]:
                raise CatalogueValidationError("line type inner diameter must be below outer")
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


_WAVE_NAME = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]*")


def _offsets(values: Iterable[float]) -> list[float]:
    """Return the offsets as floats, checked with ``validate.finite_values``."""
    if isinstance(values, (str, bytes, bytearray, memoryview)):
        raise ValueError("vessel_offsets_m must be a sequence of numbers, not text")
    # A NumPy array (masked or not) goes to the check as it is, so its mask is seen.
    array = validate.finite_values(
        "vessel_offsets_m", values if isinstance(values, np.ndarray) else list(values))
    if array.ndim != 1:
        raise ValueError("vessel_offsets_m must be one-dimensional")
    if array.size == 0:
        raise ValueError("vessel_offsets_m must not be empty")
    # + 0.0 turns -0.0 into 0.0, so its ID is _x0, not _xm0.
    offsets = [float(value) + 0.0 for value in array]
    if len(set(offsets)) != len(offsets):
        raise ValueError("vessel_offsets_m must be unique")
    return offsets


def _waves(waves: Iterable[dict[str, Any]]) -> list[dict[str, Any]]:
    """Return the waves with float height and period, checked with ``validate.positive``."""
    if isinstance(waves, (str, bytes, dict)):
        raise ValueError("waves must be a list of wave dictionaries")
    checked = []
    for wave in list(waves):
        if not isinstance(wave, dict):
            raise ValueError(f"each wave must be a dictionary, got {wave!r}")
        missing = {"name", "height_m", "period_s"} - wave.keys()
        if missing:
            raise ValueError(f"wave is missing {sorted(missing)}")
        name = wave["name"]
        if not isinstance(name, str) or not _WAVE_NAME.fullmatch(name):
            raise ValueError("wave name must be text of letters, digits, '_' and '-', "
                             f"starting with a letter or digit, got {name!r}")
        checked.append({**wave, "name": name,
                        "height_m": validate.positive("wave height_m", wave["height_m"]),
                        "period_s": validate.positive("wave period_s", wave["period_s"])})
    if not checked:
        raise ValueError("waves must not be empty")
    names = [wave["name"] for wave in checked]
    if len(set(names)) != len(names):
        raise ValueError(f"wave names must be unique, got {names}")
    return checked


def _tag(value: float) -> str:
    return f"{value:g}".replace(".", "p").replace("-", "m")


def _end_a_xy(end_a: dict[str, Any]) -> tuple[float, float]:
    """Return End A's global (x, y): host position plus the rotated position on the host."""
    x0, y0 = end_a["host_position_m"][:2]
    dx, dy = end_a["position_on_host_m"][:2]
    heading = math.radians(end_a["host_heading_deg"])
    return (x0 + dx * math.cos(heading) - dy * math.sin(heading),
            y0 + dx * math.sin(heading) + dy * math.cos(heading))


def _anchor_xy(row: dict[str, Any]) -> tuple[float, float]:
    """Return the global (x, y) of the line system's seabed end.

    A row with a lower line (mid-water arch, spar clamp) has its upper End B
    on a buoy, so the seabed end is the lower line's End B.
    """
    end = row["lower_line"]["end_b"] if "lower_line" in row else row["end_b"]
    return end["position_m"][0], end["position_m"][1]


def _offset_relative_to_anchor(row: dict[str, Any], end_a: dict[str, Any],
                               offset: float) -> str:
    if offset == 0.0:
        return "mean"
    ax, ay = _anchor_xy(row)
    mean_x, mean_y = _end_a_xy(row["end_a"])
    x, y = _end_a_xy(end_a)
    before = math.hypot(ax - mean_x, ay - mean_y)
    after = math.hypot(ax - x, ay - y)
    if after < before:
        return "near"
    if after > before:
        return "far"
    return "neither: same horizontal distance to the anchor"


def expand_cases(rows: list[dict[str, Any]], *, waves: list[dict[str, Any]],
                 vessel_offsets_m: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x regular waves x mean vessel offsets into neutral case specs.

    ``waves`` items: ``name``, ``height_m``, ``period_s`` (Dean stream, in the
    row's wave direction). A vessel offset is added to the host's global x.
    A positive offset therefore moves the host toward the anchor (a near
    offset) when the anchor lies at larger x than End A, as in the A01
    catenary, lazy-wave and steep-wave rows, and away from it (a far offset)
    when the anchor lies at smaller x, as in the A02 lazy-S row. Each case's
    ``load_case["offset_relative_to_anchor"]`` says which: ``"near"`` or
    ``"far"`` when the horizontal End A to anchor distance falls or grows,
    ``"mean"`` at offset 0. The anchor is the seabed end of the line system:
    End B, or the lower line's End B when the row has a lower line.

    Accepted domain (checked with ``digitalmodel.common.validate``):

    - ``rows``: rows returned by ``load_flexible_rows``; ``[]`` gives ``[]``.
    - ``waves``: a non-empty list of dictionaries. ``height_m`` and
      ``period_s`` are finite real scalars above zero (``validate.positive``;
      Python or NumPy integers and floats). ``name`` is text of letters,
      digits, ``_`` and ``-`` that starts with a letter or digit, and the
      names are unique.
    - ``vessel_offsets_m``: a non-empty, one-dimensional sequence of finite
      real numbers in metres (``validate.finite_values``), with no two equal;
      ``-0.0`` is read as ``0.0``.

    Booleans, NumPy booleans, masked entries, NaN, infinity, ``None``,
    timedelta, datetime, complex values and text are refused with
    ``TypeError`` or ``ValueError``, as is a missing wave key. A case list
    with IDs that coincide after case folding or offset rounding to 6
    significant figures is refused because each ID names an output folder.
    """
    offsets = _offsets(vessel_offsets_m)
    waves = _waves(waves)
    cases = []
    for row in rows:
        env = row["source_environment"]
        for wave in waves:
            cited = (wave["height_m"] == env["wave"]["height_m"]
                     and wave["period_s"] == env["wave"]["period_s"])
            for offset in offsets:
                end_a = json.loads(json.dumps(row["end_a"]))
                end_a["host_position_m"][0] += offset
                criteria = {name: {"minimum_bend_radius_m": props["minimum_bend_radius_m"]
                                   if props["minimum_bend_radius_m"] is not None
                                   else "not established: not given in the source",
                                   "allowable_tension_n": props["allowable_tension_n"]
                                   if props["allowable_tension_n"] is not None
                                   else "not established: not given in the source"}
                            for name, props in row["line_types"].items()}
                cases.append({
                    "case_id": f"{row['id']}_{wave['name']}_x{_tag(offset)}",
                    "geometry": {"type": "flexible_riser", "configuration": row["configuration"],
                                 "host_type": row["host_type"], "end_a": end_a,
                                 "end_b": json.loads(json.dumps(row["end_b"])),
                                 "end_b_support": row["end_b_support"],
                                 "sections": [dict(s) for s in row["sections"]],
                                 "total_length_m": sum(s["length_m"] for s in row["sections"]),
                                 **({"mid_water_arch": json.loads(json.dumps(row["mid_water_arch"]))}
                                    if "mid_water_arch" in row else {}),
                                 **({"tether": json.loads(json.dumps(row["tether"]))}
                                    if "tether" in row else {}),
                                 **{key: json.loads(json.dumps(row[key]))
                                    for key in ("arch_buoy", "arch_moorings", "clamp_buoy",
                                                "tether_line")
                                    if key in row},
                                 **({"lower_line": {
                                         **json.loads(json.dumps(row["lower_line"])),
                                         "total_length_m": sum(
                                             s["length_m"] for s in row["lower_line"]["sections"])}}
                                    if "lower_line" in row else {})},
                    "materials": {"line_types": {k: dict(v) for k, v in row["line_types"].items()},
                                  "contents": dict(row["contents"])},
                    "environment": {
                        "water_depth_m": row["water_depth_m"],
                        "water_density_kg_m3": env["water_density_kg_m3"],
                        "waves": {"type": "dean_stream", "height_m": wave["height_m"],
                                  "period_s": wave["period_s"],
                                  "direction_deg": env["wave"]["direction_deg"]},
                        "wave_source": ("cited: row source environment" if cited
                                        else "parametric input, not site data"),
                        "current": "not included",
                    },
                    "soil": {**row["seabed"]},
                    "load_case": {"type": "regular_wave", "wave": wave["name"],
                                  "vessel_offset_m": offset,
                                  "offset_relative_to_anchor":
                                      _offset_relative_to_anchor(row, end_a, offset),
                                  "offset_source": ("cited: row layout" if offset == 0.0
                                                    else "parametric input")},
                    "criteria": criteria,
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "source_dir": row["source_dir"], "line_name": row["line_name"],
                                "gaps": list(row["gaps"])},
                })
    ids = [case["case_id"].casefold() for case in cases]
    if len(set(ids)) != len(ids):
        repeated = sorted({case_id for case_id in ids if ids.count(case_id) > 1})
        raise ValueError(f"case IDs must be unique, got repeats {repeated}")
    return cases


def to_modular_spec(case: dict[str, Any]) -> dict[str, Any]:
    """Write a case from ``expand_cases`` as a ``ProjectInputSpec`` (m, te, kN).

    For each riser line type, OD and axial drag diameter must be positive
    finite reals. Axial Cd and Ca must be non-negative finite reals. Stress
    diameters default independently to the pipe diameters when null and
    must be finite with 0 <= ID < OD. Other fields follow the catalogue.
    """
    geometry, materials, env, soil = (case["geometry"], case["materials"],
                                      case["environment"], case["soil"])
    if "clamp_buoy" in geometry:
        raise ValueError("the bridge does not build a two-line riser on a 6D spar buoy "
                         "clamp with a tether line: not established")
    if "mid_water_arch" in geometry:
        raise ValueError("the bridge does not build a mid-water arch (6D buoy, clamp "
                         "constraint, bridles and tethers): not established")
    names = {name: f"lt{index}" for index, name in enumerate(materials["line_types"], 1)}
    line_types = []
    for name, props in materials["line_types"].items():
        od = validate.positive(f"{name} outer diameter", props.get("outer_diameter_m"))
        axial_d = validate.positive(
            f"{name} axial drag diameter", props.get("axial_drag_diameter_m"))
        axial_cd = validate.non_negative(
            f"{name} axial Cd", props.get("axial_drag_coefficient"))
        axial_ca = validate.non_negative(
            f"{name} axial Ca", props.get("axial_added_mass_coefficient"))
        # OrcaFlex takes a null stress diameter as the line's own OD or ID, so
        # resolve each one on its own and require a positive wall area.
        stress_od = validate.positive(
            f"{name} stress OD",
            od if props["stress_od_m"] is None else props["stress_od_m"])
        stress_id = validate.non_negative(
            f"{name} stress ID",
            props["inner_diameter_m"] if props["stress_id_m"] is None else props["stress_id_m"])
        if stress_id >= stress_od:
            raise ValueError(f"{name}: stress ID {stress_id} m must be less than "
                             f"stress OD {stress_od} m")
        entry = {
            "name": names[name],
            "description": name,
            "outer_diameter": od,
            "inner_diameter": props["inner_diameter_m"],
            "mass_per_length": props["mass_per_length_kg_m"] / 1000.0,
            "bending_stiffness": props["bending_stiffness_nm2"] / 1000.0,
            "axial_stiffness": props["axial_stiffness_n"] / 1000.0,
            "torsional_stiffness": props["torsional_stiffness_nm2"] / 1000.0,
            "poisson_ratio": 0.5,
            "drag_coefficient": props["normal_drag_coefficient"] * props["drag_diameter_m"] / od,
            "added_mass_coefficient": props["normal_added_mass_coefficient"],
            "axial_drag_coefficient": axial_cd * axial_d / od,
            "axial_added_mass_coefficient": axial_ca,
            "stress_od": props["stress_od_m"],
            "stress_id": props["stress_id_m"],
            "seabed_lateral_friction": soil["lateral_friction"],
        }
        if props["minimum_bend_radius_m"] is not None:
            entry["min_bend_radius"] = props["minimum_bend_radius_m"]
        if props["allowable_tension_n"] is not None:
            entry["allowable_tension"] = props["allowable_tension_n"] / 1000.0
        line_types.append(entry)
    end_a, end_b = geometry["end_a"], geometry["end_b"]
    if "arch_buoy" in geometry:
        return _arch_modular_spec(case, line_types, names)
    line_name = "Flexible riser"
    tether_parts: dict[str, Any] = {}
    line_extra: dict[str, Any] = {}
    if "tether" in geometry:
        tether = geometry["tether"]
        clamp = tether["clamp"]
        tether_parts = {
            "clump_types": [{
                "name": clamp["clump_type"],
                "mass": clamp["mass_kg"] / 1000.0,
                "volume": clamp["volume_m3"],
                "height": clamp["height_m"],
                "drag_area": list(clamp["drag_area_m2"]),
                "drag_coefficient": list(clamp["drag_coefficient"]),
                "added_mass_coefficient": list(clamp["added_mass_coefficient"]),
            }],
            "links": [{
                "name": tether["link"],
                "link_type": "tether",
                "connections": [
                    {"object_name": "Anchored", "x": tether["anchor_position_m"][0],
                     "y": tether["anchor_position_m"][1], "z": tether["anchor_position_m"][2]},
                    {"object_name": line_name, "x": 0.0, "y": 0.0,
                     "z": tether["line_arclength_m"], "z_relative_to": "End A"},
                ],
                "unstretched_length": tether["unstretched_length_m"],
                "stiffness": tether["axial_stiffness_n"] / 1000.0,
            }],
        }
        line_extra = {"clump_attachments": {"clump_type": clamp["clump_type"],
                                            "start_arc_length": clamp["arclength_m"],
                                            "end_arc_length": clamp["arclength_m"],
                                            "spacing": 1.0}}
    return {
        "metadata": {"name": case["case_id"], "description": f"Flexible {geometry['configuration']} riser",
                     "structure": "riser", "operation": "production",
                     "project": "Flexible riser database (#7291)", "version": "1.0"},
        "environment": {
            "water": {"depth": env["water_depth_m"], "density": env["water_density_kg_m3"] / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": soil["normal_stiffness_n_m_m2"] / 1000.0,
                                     "shear": soil["shear_stiffness_n_m_m2"] / 1000.0}},
            "waves": {"type": "dean_stream", "height": env["waves"]["height_m"],
                      "period": env["waves"]["period_s"],
                      "direction": env["waves"]["direction_deg"], "stream_order": 5},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": list(end_a["host_position_m"]),
                       "orientation": [0, 0, end_a["host_heading_deg"]]},
            "line_types": line_types,
            **tether_parts,
            "lines": [{
                "name": line_name,
                "configuration": geometry["configuration"],
                "end_a": {"type": "vessel", "name": "Host",
                          "position": list(end_a["position_on_host_m"]),
                          "azimuth": end_a["azimuth_deg"],
                          "declination": end_a["declination_deg"]},
                "end_b": {"type": "anchor", "position": list(end_b["position_m"]),
                          "azimuth": end_b["azimuth_deg"],
                          "declination": end_b["declination_deg"]},
                "sections": [{"line_type": names[s["line_type"]], "length": s["length_m"],
                              "segment_length": min(1.0, s["length_m"])}
                             for s in geometry["sections"]],
                "contents": {"density": materials["contents"]["density_kg_m3"] / 1000.0,
                             "pressure": materials["contents"]["pressure_pa"] / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
                **line_extra,
            }],
        },
        "simulation": {"time_step": 0.1, "stages": [7, 35]},
    }


ARCH_BRIDGE_GAPS = (
    "not established: static or dynamic results; no OrcaFlex statics run (no licence)",
    "not carried: the host vessel type (RAOs, displacement); the generator's default "
    "vessel type is written",
    "not carried: the Arch drag area moments, drag moment coefficients, hydrodynamic "
    "inertia, added inertia coefficients, damping, slam and contact data (not catalogued; "
    "OrcaFlex defaults apply)",
    "not carried: the umbilical pair on the same arch (data/umbilicals, "
    "subsea.umbilicals.steep_s_assembly)",
    "not carried: tether and bridle end orientation angles and the chain's compression "
    "limit and outer contact diameter",
    "not carried: the lower line's as-laid seabed friction policy and the spline statics "
    "starting shape; statics step 1 is Catenary",
    "not established: tether and bridle breaking load, anchor type and holding capacity",
)


def _arch_modular_spec(case: dict[str, Any], line_types: list[dict[str, Any]],
                       names: dict[str, str]) -> dict[str, Any]:
    """A two-line riser on the free 6D buoy of a mid-water arch, with its chain.

    The upper line runs from the host to the buoy, the lower line from the
    buoy to the seabed anchor; the tethers run from a free End A to the
    anchor and the bridles from the buoy to each tether's End A. The chain's
    drag acts on its drag diameters, so the bridge keeps the drag per metre
    on the OD: ``Cd_OD = Cd D_drag / OD``. The end bending stiffness of
    the upper line's buoy end and both lower-line ends is the catalogue's
    (``infinite`` is a fixed end, written as OrcaFlex ``Infinity``); the host
    end and the chain ends keep the generator's 0 (pinned), as in the example. Segment lengths are 1 m or the
    section length if shorter. A seabed tether on the lower line (pliant-S) is
    written as a riser link from the anchor to the line at its held arclength
    and end. The buoy keeps the catalogue's initial position and attitude.
    ``ARCH_BRIDGE_GAPS`` names what is not carried.

    Accepted domain of the inputs this function checks
    (``digitalmodel.common.validate``): chain OD and both drag diameters real,
    finite and positive; chain normal and axial Cd real, finite and
    non-negative; the buoy attitude three finite reals (deg). Booleans, NaN,
    None, text, time and complex values and masked entries are refused. The
    other inputs come from a schema-checked catalogue row.
    """
    geometry, materials, env, soil = (case["geometry"], case["materials"],
                                      case["environment"], case["soil"])
    arch, moorings, lower = geometry["arch_buoy"], geometry["arch_moorings"], geometry["lower_line"]
    buoy = arch["buoy"]
    end_a, end_b = geometry["end_a"], geometry["end_b"]
    chain = moorings["line_type"]
    # Refuse before Cd is scaled: a boolean, NaN, zero or negative diameter
    # would write a wrong or no chain drag (#8405 after-merge read).
    od = validate.positive("chain outer_diameter_m", chain["outer_diameter_m"])
    normal_cd = (validate.non_negative("chain normal_drag_coefficient",
                                       chain["normal_drag_coefficient"])
                 * validate.positive("chain normal_drag_diameter_m",
                                     chain["normal_drag_diameter_m"]) / od)
    axial_cd = (validate.non_negative("chain axial_drag_coefficient",
                                      chain["axial_drag_coefficient"])
                * validate.positive("chain axial_drag_diameter_m",
                                    chain["axial_drag_diameter_m"]) / od)
    attitude = validate.finite_values("arch buoy_initial_attitude_deg",
                                      arch["buoy_initial_attitude_deg"])
    if attitude.shape != (3,):
        raise ValueError("arch buoy_initial_attitude_deg must hold three values")
    chain_name = "lt_chain"
    line_types = [*line_types, {
        "name": chain_name,
        "description": chain["name"],
        "outer_diameter": od,
        "inner_diameter": 0.0,
        "mass_per_length": chain["mass_per_length_kg_m"] / 1000.0,
        "bending_stiffness": chain["bending_stiffness_nm2"] / 1000.0,
        "axial_stiffness": chain["axial_stiffness_n"] / 1000.0,
        "torsional_stiffness": 0.0,
        "poisson_ratio": 0.5,
        "drag_coefficient": normal_cd,
        "axial_drag_coefficient": axial_cd,
        "added_mass_coefficient": chain["normal_added_mass_coefficient"],
        "axial_added_mass_coefficient": chain["axial_added_mass_coefficient"],
        "seabed_lateral_friction": soil["lateral_friction"],
    }]

    def sections(items: list[dict[str, Any]]) -> list[dict[str, Any]]:
        return [{"line_type": names[s["line_type"]], "length": s["length_m"],
                 "segment_length": min(1.0, s["length_m"])} for s in items]

    def chain_line(item: dict[str, Any], end_a: dict[str, Any],
                   end_b: dict[str, Any]) -> dict[str, Any]:
        return {"name": item["line_name"], "end_a": end_a, "end_b": end_b,
                "sections": [{"line_type": chain_name, "length": item["length_m"],
                              "segment_length": min(1.0, item["length_m"])}],
                "contents": {"density": 0.0}}

    tethers = [chain_line(t, {"type": "free", "position": list(t["end_a"]["free_position_m"])},
                          {"type": "anchor", "position": list(t["end_b"]["position_m"]),
                           "azimuth": t["end_b"]["azimuth_deg"],
                           "declination": t["end_b"]["declination_deg"]})
               for t in moorings["tethers"]]
    bridles = [chain_line(b, {"type": "buoy", "name": buoy,
                              "position": list(b["end_a"]["position_on_buoy_m"])},
                          {"type": "line", "name": b["end_b"]["line"], "position": [0.0, 0.0, 0.0],
                           "z_relative_to": b["end_b"]["line_end"]})
               for b in moorings["bridles"]]
    lower_contents = lower["contents"]

    def stiffness(end: dict[str, Any]) -> float:
        """Catalogue N.m/rad (or ``infinite``, a fixed end) in kN.m/rad."""
        value = end["bending_stiffness_n_m_per_rad"]
        return math.inf if value == "infinite" else value / 1000.0
    # The generator has no steep-S label; the label does not change the built
    # lines (the umbilical writer uses the same one).
    label = {"steep_s": "steep_wave", "pliant_s": "pliant_wave"}[geometry["configuration"]]
    links: dict[str, Any] = {}
    if "tether" in lower:
        tether = lower["tether"]
        links = {"links": [{
            "name": tether["link"],
            "link_type": "tether",
            "connections": [
                {"object_name": "Anchored", "x": tether["anchor_position_m"][0],
                 "y": tether["anchor_position_m"][1], "z": tether["anchor_position_m"][2]},
                {"object_name": lower["line_name"], "x": 0.0, "y": 0.0,
                 "z": tether["line_arclength_m"], "z_relative_to": tether["arclength_from"]},
            ],
            "unstretched_length": tether["unstretched_length_m"],
            "stiffness": tether["axial_stiffness_n"] / 1000.0,
        }]}
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Flexible {geometry['configuration']} riser on a mid-water arch",
                     "structure": "riser", "operation": "production",
                     "project": "Flexible riser database (#7291)", "version": "1.0"},
        "environment": {
            "water": {"depth": env["water_depth_m"], "density": env["water_density_kg_m3"] / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": soil["normal_stiffness_n_m_m2"] / 1000.0,
                                     "shear": soil["shear_stiffness_n_m_m2"] / 1000.0}},
            "waves": {"type": "dean_stream", "height": env["waves"]["height_m"],
                      "period": env["waves"]["period_s"],
                      "direction": env["waves"]["direction_deg"], "stream_order": 5},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": list(end_a["host_position_m"]),
                       "orientation": [0, 0, end_a["host_heading_deg"]]},
            "buoys": [{
                "name": buoy, "connection": "Free",
                "position": list(arch["buoy_initial_position_m"]),
                "attitude": [float(v) for v in attitude],
                "mass": arch["buoy_mass_kg"] / 1000.0,
                "moments_of_inertia": [v / 1000.0 for v in arch["moments_of_inertia_kg_m2"]],
                "centre_of_mass": list(arch["centre_of_mass_m"]),
                "volume": arch["buoy_volume_m3"], "height": arch["height_m"],
                "centre_of_volume": list(arch["centre_of_volume_m"]),
                "drag_area": list(arch["drag_area_m2"]),
                "drag_coefficient": list(arch["drag_coefficient"]),
                "added_mass_coefficient": list(arch["added_mass_coefficient"]),
            }],
            "line_types": line_types,
            **links,
            "lines": [
                {"name": case["sources"]["line_name"],
                 "configuration": label,
                 "end_a": {"type": "vessel", "name": "Host",
                           "position": list(end_a["position_on_host_m"]),
                           "azimuth": end_a["azimuth_deg"],
                           "declination": end_a["declination_deg"]},
                 "end_b": {"type": "buoy", "name": buoy, "position": list(end_b["position_m"]),
                           "azimuth": end_b["azimuth_deg"],
                           "declination": end_b["declination_deg"],
                           "bending_stiffness": stiffness(end_b)},
                 "sections": sections(geometry["sections"]),
                 "contents": {"density": materials["contents"]["density_kg_m3"] / 1000.0,
                              "pressure": materials["contents"]["pressure_pa"] / 1000.0},
                 "statics_method": "Catenary", "statics_step2": "Full statics"},
                {"name": lower["line_name"],
                 "configuration": label,
                 "end_a": {"type": "buoy", "name": buoy,
                           "position": list(lower["end_a"]["position_on_buoy_m"]),
                           "azimuth": lower["end_a"]["azimuth_deg"],
                           "declination": lower["end_a"]["declination_deg"],
                           "bending_stiffness": stiffness(lower["end_a"])},
                 "end_b": {"type": "anchor", "position": list(lower["end_b"]["position_m"]),
                           "azimuth": lower["end_b"]["azimuth_deg"],
                           "declination": lower["end_b"]["declination_deg"],
                           "bending_stiffness": stiffness(lower["end_b"])},
                 "sections": sections(lower["sections"]),
                 "contents": {"density": lower_contents["density_kg_m3"] / 1000.0,
                              "pressure": lower_contents["pressure_pa"] / 1000.0},
                 "statics_method": "Catenary", "statics_step2": "Full statics"},
                *tethers, *bridles,
            ],
        },
        "simulation": {"time_step": 0.1, "stages": [7, 35]},
    }
