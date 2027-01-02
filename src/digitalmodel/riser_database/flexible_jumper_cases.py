"""Flexible jumpers: cited catalogue, layout hand checks and neutral case specs.

The catalogue in ``data/flexible_jumpers/`` holds flexible jumper
configurations read from public examples, one citation per row. The first
rows are the production, gas injection and water injection jumpers of the
public OrcaFlex example A03 "Jumper to high tower" (Orcina, OrcaFlex 11.6b):
flexible jumpers from a spread-moored FPSO to the top buoyancy can of a
riser tower in 1350 m of water. A03 includes/07_lines.yml has three
uniform production lines (Product N Out, Product N In and Product S In)
with distinct connections. Product S Out has slug flow and is excluded.
The converted copy is held in
``docs/domains/orcaflex/examples/modular/A03/``. ``extract_row`` reads a row
back from those files (SI units, converted from te, kN and kN.m2 to kg, N and
N.m2), and a test keeps each catalogue row equal to its extraction.

``submerged_weight_n_m`` and ``end_positions_m`` are closed-form hand checks:
the jumper's weight in water with its contents, and the global end positions
from which the chord length and the slack ratio (line length / chord) follow.
``expand_cases`` turns rows x sea states x mean vessel offsets into
solver-neutral case specs, and ``to_modular_spec`` writes one as a
``ProjectInputSpec`` dictionary for the OrcaFlex modular generator. Nothing
is run in a licensed solver.

Limits:
- End B positions use the tower can's initial position from the example, not
  its static equilibrium position, which the solver finds. The chord length
  and slack ratio are therefore layout screens, not static results.
- The tower can is a 6D buoy in the example. ``to_modular_spec`` writes a
  modular-generator spec with the can held fixed: End B is a ``fixed`` end
  at the can connection's initial global position, so can motion and the
  can's static equilibrium are not modelled. ``extract_tower`` reads the
  can's spar-buoy data and the anchored tower lines below it, with two
  hand checks (``can_net_buoyancy_n``, ``tower_lines_submerged_weight_n``).
  ``to_modular_spec(case, tower=...)`` writes the can instead as a free
  lumped buoy (``lumped_can_equivalent``, a stated equivalence: loads at one
  point, drag moments and rotational added inertia of the stack written as
  zero) with the tower lines below it; that spec holds one jumper, so the
  other jumpers' loads on the can are absent. ``to_modular_spec_shared_can``
  writes several jumpers on the same host, environment and can into one
  spec, so all their loads act on the can. The mesh target (2 m) and the
  simulation stages are modelling choices, not source values.
- The example varies normal drag with Reynolds number. Each line type
  carries the full table as ``normal_drag_vs_reynolds`` ([Re, Cd] pairs);
  ``normal_drag_coefficient`` is only the table's first (subcritical) value,
  and a row gap says so. ``to_modular_spec`` writes the table as a riser
  ``drag_tables`` entry named ``"<line type> drag"`` and the line type's
  drag coefficient names it, as A03's jumper line types name 'Generic Drag';
  a line type without a table keeps the number. The solver picks Cd from the
  Reynolds number with the environment's kinematic viscosity (the modular
  generator's default 1.35e-06 m2/s equals A03's). No drag value at a given
  flow is computed here.
- Submerged weights use g = 9.80665 m/s2 (standard gravity). That OrcaFlex's
  SI g is this value is assumed: the OrcaFlex help says the SI system fixes g
  but does not print the value (``GRAVITY_BASIS``).
- Minimum bend radius, allowable tension, design pressure and temperature,
  and the flexible pipe layer structure are not given in the example and are
  recorded as not established.
- Sea states other than a row's own and vessel offsets are parametric
  inputs, not site data.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any, Iterable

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

DATABASE = "flexible_jumpers"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

# Standard acceleration of gravity, m/s2 (3rd CGPM, 1901; ISO 80000-3).
# A03 uses the SI units system and sets no g of its own. The OrcaFlex help
# (General data) says that selecting SI fixes g, but it does not print the
# value, so OrcaFlex's SI g is assumed here to be standard gravity.
STANDARD_GRAVITY = 9.80665
GRAVITY_BASIS = ("assumed: OrcaFlex SI g taken as standard gravity 9.80665 m/s2; "
                 "the OrcaFlex help says SI fixes g but does not print the value")

_CONNECTION = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
               "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
               "ConnectionzRelativeTo")
_STIFFNESS = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
_SECTIONS = "LineType, Length, TargetSegmentLength"


def _include(source_dir: Path, name: str) -> Any:
    return yaml.safe_load((source_dir / "includes" / name).read_text(encoding="utf-8"))


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    if not isinstance(name, str):
        raise TypeError(f"object name must be text, got {name!r}")
    for item in items:
        if item["Name"] == name:
            return item
    raise KeyError(f"no object named {name!r}")


def _number(value: Any) -> Any:
    """A source-file value with PyYAML's unparsed exponents (``212e6``) read.

    PyYAML reads an exponent without a decimal point or sign as text, so text
    is read with ``float``; malformed text raises ``ValueError``. Other values
    pass unchanged, so a boolean (YAML ``Yes``) still reaches the
    ``validate`` check that refuses it.
    """
    return float(value) if isinstance(value, str) else value


def _drag_table(pairs: Any) -> list[list[float]]:
    """An OrcaFlex Reynolds-number drag table as [Re, Cd] pairs.

    Re must be finite, positive and strictly increasing (two Re equal within
    rel_tol 1e-9, such as 0.3 and 0.1 + 0.2, count as equal and are refused);
    Cd finite and non-negative. PyYAML reads an exponent without a decimal
    point (``10e3``) as text, so text from the example file is read with
    ``float`` first.
    """
    table = [[validate.positive("Reynolds number", _number(re_)),
              validate.non_negative("drag", _number(cd))] for re_, cd in pairs]
    if len(table) < 2 or any(a[0] >= b[0] or math.isclose(a[0], b[0], rel_tol=1e-9)
                             for a, b in zip(table, table[1:])):
        raise ValueError("a drag table needs at least two strictly increasing Reynolds numbers")
    return table


def _end_fixity(stiffness: Any) -> str:
    """OrcaFlex end bending stiffness 0 is pinned and Infinity is fixed."""
    if stiffness == "Infinity":
        return "fixed"
    value = validate.finite("connection bending stiffness", stiffness)
    if value == 0.0:
        return "pinned"
    raise ValueError("finite non-zero end bending stiffness is not supported")


def extract_row(source_dir: str | Path, line_name: str) -> dict[str, Any]:
    """Read the catalogue fields of one example jumper line, in SI units.

    Supply the converted A03 directory and a non-empty uniform line name.
    End A must be on a vessel and End B on a level 6D buoy. Each connection
    must have all eight fields through release stage, including three finite
    real coordinates in metres, azimuth in [0, 360] degrees and declination
    in [0, 180] degrees. The release stage itself may be null.
    """
    source_dir = Path(source_dir)
    if not isinstance(line_name, str) or not line_name:
        raise TypeError("line_name must be non-empty text")
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("extract_row reads SI examples only")
    env = _include(source_dir, "03_environment.yml")["Environment"]
    if env.get("SeabedType") != "Flat":
        raise ValueError("extract_row reads flat seabeds only")
    line = _named(_include(source_dir, "07_lines.yml")["Lines"], line_name)
    types = _include(source_dir, "05_line_types.yml")["LineTypes"]
    var = _include(source_dir, "02_var_data.yml").get("VariableData", {})
    tables = {item["Name"]: _drag_table(item["IndependentValue, DependentValue"])
              for item in var.get("Dragcoefficient", [])}
    if line.get("ContentsMethod") != "Uniform":
        raise ValueError("extract_row reads uniform contents only")
    if any(wave.get("WaveType") != "Dean stream" for wave in env["WaveTrains"]):
        raise ValueError("extract_row reads Dean stream wave trains only")
    vessel_a, buoy_b = line[_CONNECTION]
    # A03 vessel and buoy rows end at ConnectionReleaseStage. A missing
    # coordinate would otherwise shift an angle into the position slice.
    if any(not isinstance(end, list) or len(end) != 8 for end in (vessel_a, buoy_b)):
        raise ValueError("A03 jumper connections require eight fields at each end")
    vessel = _named(_include(source_dir, "06_vessels.yml")["Vessels"], vessel_a[0])
    buoy = _named(_include(source_dir, "08_buoys.yml")["6DBuoys"], buoy_b[0])
    if any(_point("InitialAttitude", buoy["InitialAttitude"])):
        raise ValueError("End B buoy must start level")
    fixity_a, fixity_b = (_end_fixity(pair[0]) for pair in line[_STIFFNESS])

    used: list[str] = []
    for name, _length, _segment in line[_SECTIONS]:
        if name not in used:
            used.append(name)
    line_types = {}
    for name in used:
        lt = _named(types, name)
        if lt.get("Category") != "General":
            raise ValueError("jumper line types must be General category")
        cd = lt["Cd"][0]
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
            "normal_drag_coefficient": (tables[cd][0][1] if isinstance(cd, str)
                                        else float(cd)),
            "normal_drag_vs_reynolds": (json.loads(json.dumps(tables[cd]))
                                        if isinstance(cd, str) else None),
            "normal_added_mass_coefficient": float(lt["Ca"][0]),
            "seabed_lateral_friction": float(lt["SeabedLateralFrictionCoefficient"]),
        }
    return {
        "water_depth_m": validate.positive("water_depth_m", env["SeabedOriginDepth"]),
        "line_types": line_types,
        "sections": [{"line_type": name, "length_m": validate.positive("length_m", length)}
                     for name, length, _segment in line[_SECTIONS]],
        "end_a": {
            "host_name": vessel["Name"],
            "host_position_m": _point("host_position_m", vessel["InitialPosition"]),
            "host_heading_deg": validate.in_range("host_heading_deg", vessel["Orientation"][2], 0, 360),
            "position_on_host_m": _point("position_on_host_m", vessel_a[1:4]),
            "azimuth_deg": validate.in_range("azimuth_deg", vessel_a[4], 0, 360),
            "declination_deg": validate.in_range("declination_deg", vessel_a[5], 0, 180),
            "fixity": fixity_a,
        },
        "end_b": {
            "buoy_name": buoy["Name"],
            "buoy_initial_position_m": _point("buoy_initial_position_m", buoy["InitialPosition"]),
            "position_on_buoy_m": _point("position_on_buoy_m", buoy_b[1:4]),
            "azimuth_deg": validate.in_range("azimuth_deg", buoy_b[4], 0, 360),
            "declination_deg": validate.in_range("declination_deg", buoy_b[5], 0, 180),
            "fixity": fixity_b,
        },
        "contents": {
            "density_kg_m3": validate.non_negative("ContentsDensity", line["ContentsDensity"]) * 1000,
            "pressure_pa": validate.non_negative("ContentsPressure", line["ContentsPressure"]) * 1000,
        },
        "seabed": {"normal_stiffness_n_m_m2": float(env["SeabedNormalStiffness"]) * 1000.0,
                   "shear_stiffness_n_m_m2": float(env["SeabedShearStiffness"]) * 1000.0},
        "source_environment": {
            "water_density_kg_m3": float(env["Density"]) * 1000.0,
            "wave_trains": [{"name": wave["Name"], "type": "dean_stream",
                             "height_m": float(wave["WaveHeight"]),
                             "period_s": float(wave["WavePeriod"]),
                             "direction_deg": float(wave["WaveDirection"])}
                            for wave in env["WaveTrains"]],
            "current": {"profile": "power_law",
                        "surface_speed_m_s": float(env["CurrentSpeedAtSurface"]),
                        "seabed_speed_m_s": float(env["CurrentSpeedAtSeabed"]),
                        "exponent": float(env["CurrentExponent"]),
                        "direction_deg": float(env["RefCurrentDirection"])},
        },
    }


def _axis_pair(name: str, pair: list[Any]) -> dict[str, float]:
    normal, axial = pair
    return {"normal": validate.non_negative(f"{name} normal", _number(normal)),
            "axial": validate.non_negative(f"{name} axial", _number(axial))}


# OrcaFlex connection stiffness is moment per degree (Orcina OrcaFlex 11.6
# help, ``Attachments,Flexjoints.htm``); the spec uses kN.m/rad.
_DEGREES_PER_RADIAN = 180.0 / math.pi


def _twist(stiffness: Any) -> float | None:
    """OrcaFlex end twisting stiffness (kN.m/degree) in kN.m/rad.

    Accepted domain: blank (None), ``Infinity`` (``math.inf``), or a real,
    finite value >= 0, multiplied by 180/pi. Booleans, NaN, other
    infinities, complex and time values and malformed text are refused.
    """
    if stiffness is None:
        return None
    if stiffness == "Infinity":
        return math.inf
    return validate.non_negative("twisting stiffness", _number(stiffness)) * _DEGREES_PER_RADIAN


def _check_cylinders(cylinders: list[dict[str, Any]]) -> None:
    if not cylinders:
        raise ValueError("the can has no cylinders")
    for cyl in cylinders:
        for field in ("outer_diameter_m", "length_m"):
            validate.positive(f"cylinder {field}", cyl[field])


def extract_tower(source_dir: str | Path, buoy_name: str) -> dict[str, Any]:
    """Read the tower can and the lines hanging from it, in SI units.

    Supply the converted A03 directory and the name of a spar buoy. The can
    must have three zero initial rotations and three nonnegative principal
    moments of inertia in buoy axis order (te.m2, converted to kg.m2).
    Each line from the can to an anchor must be a homogeneous pipe without
    coatings or linings. Values are converted from te, te/m3 and kPa to kg,
    kg/m3 and Pa.

    Each tower line keeps its ``IncludeTorsion`` flag and its end twisting
    stiffness (kN.m/rad, converted from the source's kN.m/degree by 180/pi;
    ``math.inf`` for ``Infinity``, None when blank). A torsion line must have
    ConnectionGamma 0 at both ends: gamma sets its zero-torque orientation and
    is not carried, so a non-zero gamma is refused rather than dropped.

    Cylinder OD and length, can mass, line OD, ID, length, target segment
    length, material density and Young's modulus must be positive. Cylinders
    are solid and pipe ID must be below OD. Coating and lining thicknesses
    are absent or zero. Drag areas, drag, added-mass and friction coefficients
    and contents density must be nonnegative. Poisson ratio is in [0, 0.5).
    Drag tables follow ``_drag_table``. Connection names must be nonblank.

    Numeric inputs must be finite real values, including Python and NumPy
    integers and floats. Numeric text such as PyYAML's ``212e6`` is parsed
    with ``float``. Malformed text, booleans, masked entries, NaN, infinities,
    None, complex and time values are refused, except for the stiffness
    conventions above.
    """
    source_dir = Path(source_dir)
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("extract_tower reads SI examples only")
    buoy = _named(_include(source_dir, "08_buoys.yml")["6DBuoys"], buoy_name)
    if buoy.get("BuoyType") != "Spar buoy":
        raise ValueError("the tower can must be a spar buoy")

    def coordinates(name: str, values: Any) -> list[float]:
        """Read three finite real values, allowing numeric text in YAML lists."""
        if isinstance(values, list):
            values = [_number(v) for v in values]
        return _point(name, values)

    if any(coordinates("InitialAttitude", buoy["InitialAttitude"])):
        raise ValueError("the tower can must start level")
    inertia = coordinates("MomentsOfInertia", buoy["MomentsOfInertia"])
    inertia_kg_m2 = [validate.non_negative("MomentsOfInertia", v) * 1000.0 for v in inertia]
    cylinders = []
    for cyl in buoy["Cylinders"]:
        if validate.non_negative("cylinder inner diameter",
                                 _number(cyl["CylinderInnerDiameter"])) != 0.0:
            raise ValueError("hollow can cylinders are not supported")
        cylinders.append({
            "outer_diameter_m": validate.positive("cylinder outer diameter",
                                                  _number(cyl["CylinderOuterDiameter"])),
            "length_m": validate.positive("cylinder length", _number(cyl["CylinderLength"])),
            "drag_area_m2": _axis_pair("cylinder drag area", cyl["DragArea"]),
            "drag_coefficient": _axis_pair("cylinder drag", cyl["DragForceCoefficient"]),
            "added_mass_coefficient": _axis_pair("cylinder added mass",
                                                 cyl["AddedMassForceCoefficient"]),
        })
    _check_cylinders(cylinders)
    types = _include(source_dir, "05_line_types.yml")["LineTypes"]
    var = _include(source_dir, "02_var_data.yml").get("VariableData", {})
    tables = {item["Name"]: item["IndependentValue, DependentValue"]
              for item in var.get("Dragcoefficient", [])}

    def pipe_value(check: Any, key: str, scale: float = 1.0) -> float:
        return check(f"{lt['Name']} {key}", _number(lt[key])) * scale

    def line_value(check: Any, key: str, scale: float = 1.0) -> float:
        return check(f"{line['Name']} {key}", _number(line[key])) * scale

    lines = []
    for line in _include(source_dir, "07_lines.yml")["Lines"]:
        end_a, end_b = line[_CONNECTION]
        if any(not end or not isinstance(end[0], str) or not end[0].strip()
               for end in (end_a, end_b)):
            raise ValueError(f"missing connection name on {line['Name']}")
        if end_a[0] != buoy_name or end_b[0] != "Anchored":
            continue
        (section,) = line[_SECTIONS]
        lt = _named(types, section[0])
        if lt.get("Category") != "Homogeneous pipe":
            raise ValueError("tower line types must be homogeneous pipes")
        for field in ("CoatingThickness", "LiningThickness"):
            if validate.non_negative(field, _number(lt.get(field, 0))) != 0:
                raise ValueError(f"tower pipe {lt['Name']} requires zero {field}")
        od = pipe_value(validate.positive, "OD")
        id_ = pipe_value(validate.positive, "ID")
        if id_ >= od:
            raise ValueError("tower line inner diameter must be below outer")
        stiff_key = next(k for k in line if k.startswith(_STIFFNESS))
        stiff = line[stiff_key]
        fixity_a, fixity_b = (_end_fixity(pair[0]) for pair in stiff)
        has_twist = "ConnectionTwistingStiffness" in stiff_key
        twist_a, twist_b = ((_twist(pair[2]) if has_twist else None) for pair in stiff)
        torsion = line.get("IncludeTorsion", False)
        if not isinstance(torsion, bool):
            raise TypeError(f"{line['Name']} IncludeTorsion must be Yes or No, got {torsion!r}")
        if torsion:
            for end in (end_a, end_b):
                if validate.finite("ConnectionGamma", _number(end[6])) != 0.0:
                    raise ValueError(f"{line['Name']} includes torsion with ConnectionGamma "
                                     f"{end[6]!r}; only gamma 0 is supported")
        cdn = lt["Cdn"]
        if isinstance(cdn, str):
            try:
                normal_cd = _drag_table(tables[cdn])[0][1]
            except (TypeError, ValueError) as exc:
                raise ValueError(f"tower drag table {cdn!r}: {exc}") from None
        else:
            normal_cd = validate.non_negative(f"{lt['Name']} normal drag", cdn)
        lines.append({
            "name": line["Name"],
            "line_type": lt["Name"],
            "include_torsion": torsion,
            "pipe": {"outer_diameter_m": od,
                     "inner_diameter_m": id_,
                     "material_density_kg_m3": pipe_value(validate.positive,
                                                          "MaterialDensity", 1000.0),
                     "youngs_modulus_pa": pipe_value(validate.positive, "E", 1000.0)},
            "length_m": validate.positive("tower line length", _number(section[1])),
            "contents_density_kg_m3": line_value(validate.non_negative,
                                                 "ContentsDensity", 1000.0),
            "contents_pressure_pa": line_value(validate.finite, "ContentsPressure", 1000.0),
            "position_on_can_m": coordinates("position on can", end_a[1:4]),
            "anchor_position_m": coordinates("anchor position", end_b[1:4]),
            "target_segment_length_m": validate.positive("target segment length",
                                                         _number(section[2])),
            "poisson_ratio": validate.in_range(f"{lt['Name']} PoissonRatio",
                                               _number(lt["PoissonRatio"]), 0.0, 0.5,
                                               high_inclusive=False),
            "normal_drag_coefficient": normal_cd,
            "axial_drag_coefficient": pipe_value(validate.non_negative, "Cdz"),
            "normal_added_mass_coefficient": pipe_value(validate.non_negative, "Can"),
            "seabed_lateral_friction": pipe_value(validate.non_negative,
                                                  "SeabedLateralFrictionCoefficient"),
            "end_a": {"azimuth_deg": validate.finite("azimuth", _number(end_a[4])),
                      "declination_deg": validate.finite("declination", _number(end_a[5])),
                      "fixity": fixity_a, "twisting_stiffness": twist_a},
            "end_b": {"azimuth_deg": validate.finite("azimuth", _number(end_b[4])),
                      "declination_deg": validate.finite("declination", _number(end_b[5])),
                      "fixity": fixity_b, "twisting_stiffness": twist_b},
        })
    if not lines:
        raise ValueError("no anchored line hangs from the tower can")
    return {
        "can": {
            "name": buoy["Name"],
            "buoy_type": "spar_buoy",
            "initial_position_m": coordinates("can initial position", buoy["InitialPosition"]),
            "mass_kg": validate.positive("can mass", _number(buoy["Mass"])) * 1000.0,
            "moments_of_inertia_kg_m2": inertia_kg_m2,
            "centre_of_mass_m": coordinates("can centre of mass", buoy["CentreOfMass"]),
            "stack_base_centre_m": coordinates("can stack base centre", buoy["StackBaseCentre"]),
            "cylinders": cylinders,
        },
        "lines": lines,
    }


def _positive_density(value: float) -> float:
    """Accept a finite, positive real water density in kg/m3."""
    return validate.positive("water_density_kg_m3", value)


def can_net_buoyancy_n(tower: dict[str, Any], *, water_density_kg_m3: float) -> float:
    """Net upward force on the fully submerged can, N: ``(rho_w * V - m) * g``.

    ``V`` is the sum of the solid cylinder volumes ``pi / 4 * D^2 * L``. The
    caller confirms full submergence; in A03 the stack spans 40 m from a
    base about 81 m below the surface.
    """
    rho_w = _positive_density(water_density_kg_m3)
    can = tower["can"]
    _check_cylinders(can["cylinders"])
    volume = sum(math.pi / 4 * c["outer_diameter_m"] ** 2 * c["length_m"]
                 for c in can["cylinders"])
    return (rho_w * volume - can["mass_kg"]) * STANDARD_GRAVITY


def tower_lines_submerged_weight_n(tower: dict[str, Any], *,
                                   water_density_kg_m3: float) -> float:
    """Total weight in water of the tower lines with contents, N.

    Per line ``(rho_s * pi / 4 * (OD^2 - ID^2) - rho_w * pi / 4 * OD^2 +
    rho_c * pi / 4 * ID^2) * g * L``. The A03 support pipe is buoyant with
    zero contents density (``Tower`` in ``includes/07_lines.yml``). The solver
    determines static tension with the jumper loads.

    Supply at least one line. Length and both diameters (m) must be positive
    with ID < OD. Water and material densities must be positive and contents
    density nonnegative (kg/m3). All inputs must be finite real scalars,
    including Python or NumPy integers and floats.
    """
    rho_w = _positive_density(water_density_kg_m3)
    if not tower["lines"]:
        raise ValueError("tower lines must not be empty")
    total = 0.0
    for line in tower["lines"]:
        pipe = line["pipe"]
        od = validate.positive("outer_diameter_m", pipe["outer_diameter_m"])
        id_ = validate.positive("inner_diameter_m", pipe["inner_diameter_m"])
        if id_ >= od:
            raise ValueError("tower line inner diameter must be below outer")
        rho_s = validate.positive("material_density_kg_m3", pipe["material_density_kg_m3"])
        rho_c = validate.non_negative("contents_density_kg_m3", line["contents_density_kg_m3"])
        length = validate.positive("length_m", line["length_m"])
        area_o = math.pi / 4 * od ** 2
        area_i = math.pi / 4 * id_ ** 2
        mass = rho_s * (area_o - area_i)
        total += (mass - rho_w * area_o + rho_c * area_i) * STANDARD_GRAVITY * length
    return total


def lumped_can_equivalent(tower: dict[str, Any]) -> dict[str, Any]:
    """The spar-buoy can as one lumped buoy, in SI units and buoy axes.

    A stated equivalence, not a source value:

    - mass, moments of inertia and centre of mass are the can's own;
    - volume is the sum of the solid cylinder volumes ``pi / 4 * D^2 * L``
      and height is the stack length;
    - OrcaFlex numbers the cylinders "backwards along their axis" (Orcina,
      "6D buoys: Spar buoy and towed fish properties"): cylinder 1 is at the
      top and the last cylinder sits on the stack base. The stack is
      therefore built upwards from the base in reverse order, each volume
      kept with its own cylinder, and the centre of volume is the
      volume-weighted mean of the cylinder centres (in A03 the tower lines
      hang from the base at z = -20 m and the jumpers connect at z = +20.5 m,
      at the top of the 40 m stack);
    - drag area per axis is the sum of the cylinder drag areas (normal for x
      and y, axial for z) and the drag coefficient keeps ``sum(Cd * A)``;
    - the added mass coefficient per axis is the volume-weighted mean, which
      keeps ``sum(Ca * rho * V)``. For a solid cylinder the spar buoy refers
      both the normal and the axial coefficient to the mass of fluid the
      cylinder displaces (Orcina, "6D buoy theory: Spar buoy and towed fish
      added mass and damping"), so the sum is kept on both axes.

    Lost in the equivalence: the hydrodynamic loads act at one point instead
    of along the stack, so the drag moments and the rotational added inertia
    of the distributed cylinders are not represented. ``to_modular_spec``
    writes them as zero.

    Accepted domain: at least one cylinder; each cylinder's outer diameter
    and length real, finite and > 0 (m); its drag areas (m2), drag and added
    mass coefficients real, finite and >= 0; can mass real, finite and > 0
    (kg); moments of inertia three real, finite values >= 0 (kg.m2); initial
    position, centre of mass and stack base centre three real, finite
    coordinates (m). NumPy integers and floats are accepted. Booleans, NumPy
    booleans, masked entries, NaN, infinities, None, complex, time values
    (np.timedelta64, timedelta, datetime) and text are refused
    (``digitalmodel.common.validate``).
    """
    can = tower["can"]
    _check_cylinders(can["cylinders"])
    cylinders = [{
        "outer_diameter_m": validate.positive("cylinder outer_diameter_m", c["outer_diameter_m"]),
        "length_m": validate.positive("cylinder length_m", c["length_m"]),
        **{key: {axis: validate.non_negative(f"cylinder {key} {axis}", c[key][axis])
                 for axis in ("normal", "axial")}
           for key in ("drag_area_m2", "drag_coefficient", "added_mass_coefficient")},
    } for c in can["cylinders"]]
    mass = validate.positive("can mass_kg", can["mass_kg"])
    inertia = validate.non_negative_values("can moments_of_inertia_kg_m2",
                                           can["moments_of_inertia_kg_m2"])
    if inertia.shape != (3,):
        raise ValueError("can moments_of_inertia_kg_m2 must hold three values")
    x0, y0, base_z = _point("can stack_base_centre_m", can["stack_base_centre_m"])
    volumes = [math.pi / 4 * c["outer_diameter_m"] ** 2 * c["length_m"] for c in cylinders]
    centres = [0.0] * len(cylinders)
    for index in reversed(range(len(cylinders))):  # last cylinder on the base
        centres[index] = base_z + cylinders[index]["length_m"] / 2
        base_z += cylinders[index]["length_m"]
    volume = sum(volumes)

    def area(axis: str) -> float:
        return sum(c["drag_area_m2"][axis] for c in cylinders)

    def cd(axis: str) -> float:
        total = area(axis)
        if total == 0:
            return 0.0
        return sum(c["drag_coefficient"][axis] * c["drag_area_m2"][axis]
                   for c in cylinders) / total

    def ca(axis: str) -> float:
        return sum(c["added_mass_coefficient"][axis] * v
                   for c, v in zip(cylinders, volumes)) / volume

    return {
        "name": can["name"],
        "initial_position_m": _point("can initial_position_m", can["initial_position_m"]),
        "mass_kg": mass,
        "moments_of_inertia_kg_m2": [float(v) for v in inertia],
        "centre_of_mass_m": _point("can centre_of_mass_m", can["centre_of_mass_m"]),
        "volume_m3": volume,
        "height_m": sum(c["length_m"] for c in cylinders),
        "centre_of_volume_m": [x0, y0, sum(v * z for v, z in zip(volumes, centres)) / volume],
        "drag_area_m2": [area("normal"), area("normal"), area("axial")],
        "drag_coefficient": [cd("normal"), cd("normal"), cd("axial")],
        "added_mass_coefficient": [ca("normal"), ca("normal"), ca("axial")],
        "basis": "stated lumped equivalent of the spar-buoy stack",
    }


def _tower_line_type(name: str, line: dict[str, Any]) -> dict[str, Any]:
    """Homogeneous pipe as a modular line type (te, kN): ``EA = E * A``,
    ``EI = E * I``, ``GJ = E / (2 * (1 + nu)) * 2 * I``.

    Accepted domain: OD, ID, material density and Young's modulus real,
    finite and > 0 with ID < OD; Poisson ratio real and finite in [0, 0.5);
    normal and axial drag, normal added mass and seabed friction
    coefficients real, finite and >= 0. Booleans, NumPy booleans, masked
    entries, NaN, None, complex, time values and text are refused
    (``digitalmodel.common.validate``).
    """
    pipe = line["pipe"]
    od = validate.positive("tower outer_diameter_m", pipe["outer_diameter_m"])
    id_ = validate.positive("tower inner_diameter_m", pipe["inner_diameter_m"])
    if id_ >= od:
        raise ValueError("tower line inner diameter must be below outer")
    area = math.pi / 4 * (od ** 2 - id_ ** 2)
    inertia = math.pi / 64 * (od ** 4 - id_ ** 4)
    e_kpa = validate.positive("tower youngs_modulus_pa", pipe["youngs_modulus_pa"]) / 1000.0
    rho = validate.positive("tower material_density_kg_m3", pipe["material_density_kg_m3"])
    nu = validate.in_range("tower poisson_ratio", line["poisson_ratio"], 0.0, 0.5,
                           high_inclusive=False)
    coefficients = {key: validate.non_negative(f"tower {key}", line[key])
                    for key in ("normal_drag_coefficient", "axial_drag_coefficient",
                                "normal_added_mass_coefficient", "seabed_lateral_friction")}
    return {
        "name": name,
        "description": line["line_type"],
        "outer_diameter": od,
        "inner_diameter": id_,
        "mass_per_length": rho / 1000.0 * area,
        "bending_stiffness": e_kpa * inertia,
        "axial_stiffness": e_kpa * area,
        "torsional_stiffness": e_kpa / (2 * (1 + nu)) * 2 * inertia,
        "poisson_ratio": nu,
        "drag_coefficient": coefficients["normal_drag_coefficient"],
        "axial_drag_coefficient": coefficients["axial_drag_coefficient"],
        "added_mass_coefficient": coefficients["normal_added_mass_coefficient"],
        "seabed_lateral_friction": coefficients["seabed_lateral_friction"],
    }


def load_jumper_rows(directory: str | Path = DATABASE_DIR, *,
                     allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Row ids must be unique, and so must each (source folder, line name) pair,
    with the line name compared ignoring case because OrcaFlex object names
    are case-insensitive.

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
    source_lines: set[tuple[str, str]] = set()
    used: set[str] = set()
    result = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        # Several physical jumpers share the same production line type.
        # OrcaFlex object names are case-insensitive, so the key is casefolded.
        source_line = (row["source_dir"], row["line_name"].casefold())
        if source_line in source_lines:
            raise CatalogueValidationError(f"duplicate source line {row['line_name']!r}")
        source_lines.add(source_line)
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
        for section in row["sections"]:
            if section["line_type"] not in row["line_types"]:
                raise CatalogueValidationError("section names an undefined line type")
        for props in row["line_types"].values():
            if props["inner_diameter_m"] >= props["outer_diameter_m"]:
                raise CatalogueValidationError("line type inner diameter must be below outer")
            table = props["normal_drag_vs_reynolds"]
            if table is not None:
                try:
                    _drag_table(table)
                except (TypeError, ValueError):
                    raise CatalogueValidationError(
                        "drag table Reynolds numbers must increase strictly") from None
                if table[0][1] != props["normal_drag_coefficient"]:
                    raise CatalogueValidationError(
                        "normal drag coefficient must be the drag table's first value")
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def submerged_weight_n_m(row: dict[str, Any], line_type: str | None = None,
                         contents_density_kg_m3: float | None = None) -> float:
    """Weight in water per unit length with contents, N/m.

    ``w = (m - rho_w * pi * OD^2 / 4 + rho_c * pi * ID^2 / 4) * g``, with the
    row's water density and, unless given, its contents density, and g as in
    ``GRAVITY_BASIS``.

    Accepted domain: ``line_type`` is None (the first section's type) or the
    name of one of the row's line types. ``contents_density_kg_m3`` is None or
    a real, finite scalar >= 0 (kg/m3). The row's OD, ID, mass per length and
    water density must be real, finite and > 0, with ID < OD, and its contents
    density real, finite and >= 0. Booleans, NaN, infinities, None (other
    than for the two optional arguments), text, complex, time values and
    masked values are refused (``digitalmodel.common.validate``).
    """
    if line_type is None:
        name = row["sections"][0]["line_type"]
    elif isinstance(line_type, str):
        name = line_type
    else:
        raise TypeError(f"line_type must be text or None, got {line_type!r}")
    props = row["line_types"][name]
    outer = validate.positive("outer_diameter_m", props["outer_diameter_m"])
    inner = validate.positive("inner_diameter_m", props["inner_diameter_m"])
    if inner >= outer:
        raise ValueError("inner diameter must be below outer diameter")
    mass = validate.positive("mass_per_length_kg_m", props["mass_per_length_kg_m"])
    rho_w = validate.positive("water_density_kg_m3",
                              row["source_environment"]["water_density_kg_m3"])
    rho_c = validate.non_negative(
        "contents_density_kg_m3",
        row["contents"]["density_kg_m3"] if contents_density_kg_m3 is None
        else contents_density_kg_m3)
    area_o = math.pi / 4 * outer ** 2
    area_i = math.pi / 4 * inner ** 2
    return (mass - rho_w * area_o + rho_c * area_i) * STANDARD_GRAVITY


def _point(name: str, values: Any) -> list[float]:
    point = validate.finite_values(name, values)
    if point.shape != (3,):
        raise ValueError(f"{name} must hold three coordinates")
    return [float(v) for v in point]


def _checked_length_m(geometry: dict[str, Any]) -> float:
    """Validate end angles and return the total unstretched section length."""
    for end in (geometry["end_a"], geometry["end_b"]):
        validate.in_range("azimuth_deg", end["azimuth_deg"], 0, 360)
        validate.in_range("declination_deg", end["declination_deg"], 0, 180)
    length = sum(validate.positive("section length_m", s["length_m"])
                 for s in geometry["sections"])
    return validate.positive("total_length_m", length)


def end_positions_m(row: dict[str, Any]) -> tuple[list[float], list[float]]:
    """Global End A and End B positions, m.

    End A is the host connection rotated by the host heading about z; End B
    is the buoy connection added to the buoy's initial position (the buoy
    starts level).

    Accepted domain: the host heading is real and finite in [0, 360] deg;
    the host position, the position on the host, the buoy initial position
    and the position on the buoy each hold exactly three real, finite
    coordinates (m). Booleans, NaN, None, text, complex, time values and
    masked entries are refused (``digitalmodel.common.validate``).
    """
    end_a, end_b = row["end_a"], row["end_b"]
    heading = math.radians(validate.in_range("host_heading_deg", end_a["host_heading_deg"],
                                             0.0, 360.0))
    x, y, z = _point("position_on_host_m", end_a["position_on_host_m"])
    hx, hy, hz = _point("host_position_m", end_a["host_position_m"])
    a = [hx + x * math.cos(heading) - y * math.sin(heading),
         hy + x * math.sin(heading) + y * math.cos(heading), hz + z]
    b = [p + q for p, q in zip(_point("buoy_initial_position_m", end_b["buoy_initial_position_m"]),
                               _point("position_on_buoy_m", end_b["position_on_buoy_m"]))]
    return a, b


def _tag(value: float) -> str:
    """An exact id tag: the shortest repr that reads back as ``value``.

    Two different floats never share a tag (``repr`` round-trips), so
    12.5 and 12.50001 give ``12p5`` and ``12p50001``. A trailing ``.0`` is
    dropped (20.0 gives ``20``), ``.`` becomes ``p``, ``-`` becomes ``m`` and
    an exponent's ``+`` is dropped (1e+22 gives ``1e22``).
    """
    text = repr(float(value))
    if text.endswith(".0"):
        text = text[:-2]
    return text.replace(".", "p").replace("-", "m").replace("+", "")


def _trains(sea_state: dict[str, Any], row: dict[str, Any]) -> tuple[list[dict], str]:
    if sea_state["name"] == "source":
        if "trains" in sea_state:
            raise ValueError("the source sea state takes the row's own wave trains")
        return ([dict(t) for t in row["source_environment"]["wave_trains"]],
                "cited: row source environment")
    trains = sea_state.get("trains")
    if not isinstance(trains, (list, tuple)) or not trains:
        raise ValueError("a parametric sea state needs at least one wave train")
    result = []
    for index, train in enumerate(trains):
        result.append({"name": f"train{index + 1}", "type": "dean_stream",
                       "height_m": validate.positive("wave height_m", train["height_m"]),
                       "period_s": validate.positive("wave period_s", train["period_s"]),
                       "direction_deg": validate.finite("wave direction_deg",
                                                        train["direction_deg"])})
    return result, "parametric input, not site data"


def expand_cases(rows: list[dict[str, Any]], *, sea_states: list[dict[str, Any]],
                 vessel_offsets_m: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x sea states x mean vessel offsets into neutral case specs.

    ``sea_states`` items have a ``name``; the name ``source`` takes the row's
    own wave trains, any other name needs ``trains`` (``height_m``,
    ``period_s``, ``direction_deg``, Dean stream). A vessel offset moves the
    host along global x; the tower can stays at its initial position. The
    row's cited current is carried in every case.

    Accepted domain: ``vessel_offsets_m`` is a non-empty one-dimensional
    sequence or array of real, finite, unique offsets (m; -0.0 is read as
    0.0, so 0.0 and -0.0 repeat); NumPy integer and float values are accepted.
    ``sea_states`` is a non-empty list of mappings with unique non-empty text
    names; a parametric train has a real, finite height and period > 0 and a
    real, finite direction (deg). Each row's section lengths are real,
    finite and > 0, and its end positions are as in ``end_positions_m``.
    End azimuths lie in [0, 360] and declinations in [0, 180] degrees.
    Booleans, NumPy booleans, NaN, None, text, complex, time values
    (np.timedelta64, datetime) and masked entries are refused
    (``digitalmodel.common.validate``). Case ids are unique: a repeat is
    refused.
    """
    if not hasattr(vessel_offsets_m, "__len__"):
        vessel_offsets_m = list(vessel_offsets_m)
    offsets = validate.finite_values("vessel_offsets_m", vessel_offsets_m)
    if offsets.ndim != 1 or offsets.size == 0:
        raise ValueError("vessel_offsets_m must be a non-empty one-dimensional sequence")
    offsets = [float(v) + 0.0 for v in offsets]
    if len(set(offsets)) != len(offsets):
        raise ValueError("vessel_offsets_m must be unique")
    if not sea_states:
        raise ValueError("sea_states must not be empty")
    names = [sea_state["name"] for sea_state in sea_states]
    if any(not isinstance(name, str) or not name for name in names):
        raise TypeError("sea state names must be non-empty text")
    if len(set(names)) != len(names):
        raise ValueError("sea state names must be unique")
    cases = []
    for row in rows:
        env = row["source_environment"]
        # Validate before shifting. Adding even a zero offset turns True into 1.0.
        host = _point("host_position_m", row["end_a"]["host_position_m"])
        length = _checked_length_m(row)
        for sea_state in sea_states:
            trains, wave_source = _trains(sea_state, row)
            for offset in offsets:
                end_a = json.loads(json.dumps(row["end_a"]))
                end_a["host_position_m"][0] = host[0] + offset
                shifted = {**row, "end_a": end_a}
                chord = validate.positive("chord_length_m", math.dist(*end_positions_m(shifted)))
                criteria = {name: {
                    "minimum_bend_radius_m": props["minimum_bend_radius_m"]
                    if props["minimum_bend_radius_m"] is not None
                    else "not established: not given in the source",
                    "allowable_tension_n": props["allowable_tension_n"]
                    if props["allowable_tension_n"] is not None
                    else "not established: not given in the source"}
                    for name, props in row["line_types"].items()}
                cases.append({
                    "case_id": f"{row['id']}_{sea_state['name']}_x{_tag(offset)}",
                    "geometry": {"type": "flexible_jumper", "service": row["service"],
                                 "host_type": row["host_type"], "end_a": end_a,
                                 "end_b": json.loads(json.dumps(row["end_b"])),
                                 "end_b_support": row["end_b_support"],
                                 "sections": [dict(s) for s in row["sections"]],
                                 "total_length_m": length,
                                 "chord_length_m": chord,
                                 "slack_ratio": validate.positive("slack_ratio", length / chord),
                                 "layout_basis": "initial positions, not static equilibrium"},
                    "materials": {"line_types": json.loads(json.dumps(row["line_types"])),
                                  "contents": dict(row["contents"])},
                    "environment": {
                        "water_depth_m": row["water_depth_m"],
                        "water_density_kg_m3": env["water_density_kg_m3"],
                        "wave_trains": trains,
                        "wave_source": wave_source,
                        "current": dict(env["current"]),
                        "current_source": "cited: row source environment",
                    },
                    "soil": dict(row["seabed"]),
                    "load_case": {"type": "regular_wave_trains", "sea_state": sea_state["name"],
                                  "vessel_offset_m": offset,
                                  "offset_source": ("cited: row layout" if offset == 0.0
                                                    else "parametric input")},
                    "criteria": criteria,
                    "hand_checks": {"submerged_weight_n_m": submerged_weight_n_m(row),
                                    "gravity_m_s2": STANDARD_GRAVITY,
                                    "gravity_basis": GRAVITY_BASIS},
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "source_dir": row["source_dir"], "line_name": row["line_name"],
                                "gaps": list(row["gaps"])},
                })
    ids = [case["case_id"] for case in cases]
    if len(set(ids)) != len(ids):
        raise ValueError("case ids repeat; give rows and sea states distinct names")
    return cases


def _spec_drag_table(name: str, pairs: Any) -> list[list[float]]:
    """A line type's [Re, Cd] table checked again for the spec, as floats.

    Each row is a list or tuple of two entries; Re real, finite, > 0 and
    strictly increasing, Cd real, finite and >= 0, at least two rows
    (``_drag_table`` with ``digitalmodel.common.validate``, which refuses
    booleans, NumPy booleans, masked entries, NaN, None, complex, time values
    and text). NumPy integer and float types are accepted and written as float.
    """
    if not isinstance(pairs, (list, tuple)):
        raise TypeError(f"{name} must be a list of [Re, Cd] rows, got {pairs!r}")
    for pair in pairs:
        if not isinstance(pair, (list, tuple)) or len(pair) != 2:
            raise ValueError(f"{name} rows must be [Re, Cd] pairs, got {pair!r}")
    for re_, cd in pairs:
        for value in (re_, cd):
            if isinstance(value, str):
                raise TypeError(f"{name} entries must be numbers, got {value!r}")
    return [[float(re_), float(cd)] for re_, cd in _drag_table(pairs)]


def _check_table_names(names: list[str]) -> None:
    """OrcaFlex variable-data names are case-insensitive: refuse a clash."""
    folded = [name.casefold() for name in names]
    for name, key in zip(names, folded):
        if folded.count(key) > 1:
            raise ValueError(f"drag table {name!r} repeats another name ignoring case")


def merged_drag_tables(specs: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """The jumper drag tables of several ``to_modular_spec`` results, each once.

    A table is named after its line type, so one name must carry one set of
    rows, and distinct names must differ ignoring case.
    """
    tables: dict[str, dict[str, Any]] = {}
    for spec in specs:
        for table in spec["riser"]["drag_tables"]:
            if tables.setdefault(table["name"], table) != table:
                raise ValueError(f"line type {table['name'].removesuffix(' drag')!r} has "
                                 "two drag tables")
    _check_table_names(list(tables))
    return list(tables.values())


def to_modular_spec(case: dict[str, Any], *,
                    tower: dict[str, Any] | None = None) -> dict[str, Any]:
    """Write a neutral jumper case as a ``ProjectInputSpec`` dictionary (m, te, kN).

    End A is on the host vessel. Without ``tower`` the can is held fixed:
    End B is a ``fixed`` end at the can connection's global position from
    ``end_positions_m`` (can initial position, level start), with the row's
    azimuth, declination and end fixity. Can motion and the can's static
    equilibrium are therefore not modelled.

    With ``tower`` (from ``extract_tower`` for the row's can) the can is a
    free lumped buoy from ``lumped_can_equivalent``, End B is on that buoy at
    the row's connection, and the anchored tower lines hang from it as
    homogeneous-pipe lines, each with its source torsion flag and end
    twisting stiffness. The case holds one jumper: the loads of the
    example's other seven jumpers (A03 has eight from the FPSO to the can;
    the catalogue holds three of them) on the can are absent.

    Accepted domain of ``tower``: as ``lumped_can_equivalent`` for the can
    and ``_tower_line_type`` for each line type; each tower line's
    ``include_torsion`` is a Python bool; end azimuth real and finite in
    [0, 360) deg and declination in [0, 180] deg; fixity ``pinned`` or
    ``fixed``; twisting stiffness None (only without torsion), ``math.inf``
    or real, finite and >= 0 (kN.m/rad); positions three real, finite
    coordinates (m); length and target segment length real, finite and > 0
    (m); contents density real, finite and >= 0 (kg/m3); contents pressure
    real and finite (Pa). Booleans, NumPy booleans, masked entries, NaN,
    None, complex, time values and text are refused
    (``digitalmodel.common.validate``).

    Accepted domain of ``case`` (as written by ``expand_cases``, checked
    again here with the same refusals): line type OD, ID and mass per length
    real, finite and > 0 with ID < OD; EI, EA, GJ, drag, added mass and
    friction coefficients real, finite and >= 0; minimum bend radius and
    allowable tension None or real, finite and > 0; end positions and host
    heading as in ``end_positions_m``; end azimuths in [0, 360) deg and
    declinations in [0, 180] deg; section lengths > 0 (m); contents density
    >= 0 and pressure finite; water depth and density > 0; wave heights and
    periods > 0 and directions finite; current speeds >= 0, exponent > 0 and
    direction finite; seabed stiffnesses >= 0.

    A line type's ``normal_drag_vs_reynolds`` is None or at least two
    [Re, Cd] pairs (``_spec_drag_table``), with Re > 0 and strictly
    increasing, equal within rel_tol 1e-9 counted as equal, and Cd >= 0.
    Given, it is written as ``riser.drag_tables`` entry ``"<line type>
    drag"`` and the line type's ``drag_coefficient`` names it; table names
    must differ ignoring case. Axial drag is left at the schema default.

    The power-law current is written as OrcaFlex ``Power law`` data,
    unchanged.
    """
    geometry, materials, env, soil = (case["geometry"], case["materials"],
                                      case["environment"], case["soil"])
    checks: list[tuple[Any, str, Any]] = []
    for name, props in materials["line_types"].items():
        checks += [(validate.positive, f"{name} {key}", props[key])
                   for key in ("outer_diameter_m", "inner_diameter_m", "mass_per_length_kg_m")]
        checks += [(validate.non_negative, f"{name} {key}", props[key])
                   for key in ("bending_stiffness_nm2", "axial_stiffness_n",
                               "torsional_stiffness_nm2", "normal_drag_coefficient",
                               "normal_added_mass_coefficient", "seabed_lateral_friction")]
        checks += [(validate.positive, f"{name} {key}", props[key])
                   for key in ("minimum_bend_radius_m", "allowable_tension_n")
                   if props[key] is not None]
        if props["inner_diameter_m"] >= props["outer_diameter_m"]:
            raise ValueError(f"{name} inner diameter must be below outer diameter")
    checks += [(validate.positive, "section length_m", s["length_m"])
               for s in geometry["sections"]]
    checks += [(validate.non_negative, "contents density_kg_m3",
                materials["contents"]["density_kg_m3"]),
               (validate.finite, "contents pressure_pa", materials["contents"]["pressure_pa"]),
               (validate.positive, "water_depth_m", env["water_depth_m"]),
               (validate.positive, "water_density_kg_m3", env["water_density_kg_m3"]),
               (validate.non_negative, "current surface_speed_m_s",
                env["current"]["surface_speed_m_s"]),
               (validate.non_negative, "current seabed_speed_m_s",
                env["current"]["seabed_speed_m_s"]),
               (validate.positive, "current exponent", env["current"]["exponent"]),
               (validate.finite, "current direction_deg", env["current"]["direction_deg"]),
               (validate.non_negative, "seabed normal stiffness",
                soil["normal_stiffness_n_m_m2"]),
               (validate.non_negative, "seabed shear stiffness",
                soil["shear_stiffness_n_m_m2"])]
    for train in env["wave_trains"]:
        checks += [(validate.positive, "wave height_m", train["height_m"]),
                   (validate.positive, "wave period_s", train["period_s"]),
                   (validate.finite, "wave direction_deg", train["direction_deg"])]
    for check, name, value in checks:
        check(name, value)
    for key in ("end_a", "end_b"):
        validate.in_range(f"{key} azimuth_deg", geometry[key]["azimuth_deg"], 0.0, 360.0,
                          high_inclusive=False)
        validate.in_range(f"{key} declination_deg", geometry[key]["declination_deg"],
                          0.0, 180.0)
    current = env["current"]
    if current.get("profile") != "power_law":
        raise ValueError("the bridge writes power-law currents only")
    names = {name: f"lt{index}" for index, name in enumerate(materials["line_types"], 1)}
    line_types = []
    drag_tables: list[dict[str, Any]] = []
    for name, props in materials["line_types"].items():
        drag: Any = props["normal_drag_coefficient"]
        table = props.get("normal_drag_vs_reynolds")
        if table is not None:
            table = _spec_drag_table(f"{name} drag table", table)
            drag = f"{name} drag"
            drag_tables.append({"name": drag,
                                "reynolds_number": [re_ for re_, _ in table],
                                "drag_coefficient": [cd for _, cd in table]})
        entry = {
            "name": names[name],
            "description": name,
            "outer_diameter": props["outer_diameter_m"],
            "inner_diameter": props["inner_diameter_m"],
            "mass_per_length": props["mass_per_length_kg_m"] / 1000.0,
            "bending_stiffness": props["bending_stiffness_nm2"] / 1000.0,
            "axial_stiffness": props["axial_stiffness_n"] / 1000.0,
            "torsional_stiffness": props["torsional_stiffness_nm2"] / 1000.0,
            "poisson_ratio": 0.5,
            "drag_coefficient": drag,
            "added_mass_coefficient": props["normal_added_mass_coefficient"],
            "seabed_lateral_friction": props["seabed_lateral_friction"],
        }
        if props["minimum_bend_radius_m"] is not None:
            entry["min_bend_radius"] = props["minimum_bend_radius_m"]
        if props["allowable_tension_n"] is not None:
            entry["allowable_tension"] = props["allowable_tension_n"] / 1000.0
        line_types.append(entry)
    _check_table_names([t["name"] for t in drag_tables])
    end_a, end_b = geometry["end_a"], geometry["end_b"]
    _checked_length_m(geometry)
    _, b_global = end_positions_m(geometry)
    stiffness = {"pinned": 0.0, "fixed": math.inf}
    jumper_end_b: dict[str, Any] = {"type": "fixed", "position": b_global}
    description = "held fixed at its initial position"
    buoys: list[dict[str, Any]] = []
    tower_lines: list[dict[str, Any]] = []
    if tower is not None:
        can = tower["can"]
        if (can["name"] != end_b["buoy_name"]
                or can["initial_position_m"] != end_b["buoy_initial_position_m"]):
            raise ValueError(f"tower can {can['name']!r} is not the case's End B buoy "
                             f"{end_b['buoy_name']!r}")
        lumped = lumped_can_equivalent(tower)
        buoys.append({
            "name": can["name"], "connection": "Free",
            "position": lumped["initial_position_m"],
            "mass": lumped["mass_kg"] / 1000.0,
            "moments_of_inertia": [v / 1000.0 for v in lumped["moments_of_inertia_kg_m2"]],
            "centre_of_mass": lumped["centre_of_mass_m"],
            "volume": lumped["volume_m3"], "height": lumped["height_m"],
            "centre_of_volume": lumped["centre_of_volume_m"],
            "drag_area": lumped["drag_area_m2"],
            "drag_coefficient": lumped["drag_coefficient"],
            "added_mass_coefficient": lumped["added_mass_coefficient"],
            "drag_area_moment": [0.0, 0.0, 0.0], "drag_moment_coefficient": [0.0, 0.0, 0.0],
            "hydrodynamic_inertia": [0.0, 0.0, 0.0],
            "added_inertia_coefficient": [0.0, 0.0, 0.0],
        })
        jumper_end_b = {"type": "buoy", "name": can["name"],
                        "position": list(end_b["position_on_buoy_m"])}
        description = "as a free lumped buoy on the anchored tower"
        tower_names: dict[str, str] = {}
        for line in tower["lines"]:
            torsion = line["include_torsion"]
            if not isinstance(torsion, bool):
                raise TypeError(f"tower line {line['name']!r} include_torsion must be "
                                f"True or False, got {torsion!r}")
            if line["line_type"] not in tower_names:
                tower_names[line["line_type"]] = f"tt{len(tower_names) + 1}"
                line_types.append(_tower_line_type(tower_names[line["line_type"]], line))
            ends = {}
            for key in ("end_a", "end_b"):
                end = line[key]
                twist = end["twisting_stiffness"]
                if twist is None:
                    if torsion:
                        raise ValueError(f"tower line {line['name']!r} includes torsion "
                                         f"but its {key} has no twisting stiffness")
                elif validate.real(f"{key} twisting stiffness", twist) == math.inf:
                    twist = math.inf
                else:
                    twist = validate.non_negative(f"{key} twisting stiffness", twist)
                ends[key] = {
                    "azimuth": validate.in_range(f"{key} azimuth_deg", end["azimuth_deg"],
                                                 0.0, 360.0, high_inclusive=False),
                    "declination": validate.in_range(f"{key} declination_deg",
                                                     end["declination_deg"], 0.0, 180.0),
                    "bending_stiffness": stiffness[end["fixity"]],
                    "twisting_stiffness": twist,
                }
            tower_lines.append({
                "name": line["name"],
                "configuration": "free_hanging",
                "include_torsion": torsion,
                "end_a": {"type": "buoy", "name": can["name"],
                          "position": _point("position_on_can_m", line["position_on_can_m"]),
                          **ends["end_a"]},
                "end_b": {"type": "anchor",
                          "position": _point("anchor_position_m", line["anchor_position_m"]),
                          **ends["end_b"]},
                "sections": [{"line_type": tower_names[line["line_type"]],
                              "length": validate.positive("tower length_m", line["length_m"]),
                              "segment_length": validate.positive(
                                  "tower target_segment_length_m",
                                  line["target_segment_length_m"])}],
                "contents": {"density": validate.non_negative(
                                 "tower contents_density_kg_m3",
                                 line["contents_density_kg_m3"]) / 1000.0,
                             "pressure": validate.finite("tower contents_pressure_pa",
                                                         line["contents_pressure_pa"]) / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            })
    jumper_end_b.update({"azimuth": end_b["azimuth_deg"],
                         "declination": end_b["declination_deg"],
                         "bending_stiffness": stiffness[end_b["fixity"]]})
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Flexible {geometry['service']} jumper to a tower can "
                                    f"{description}",
                     "structure": "riser", "operation": "in-place",
                     "project": "Flexible jumper database (#7302)", "version": "1.0"},
        "environment": {
            "water": {"depth": env["water_depth_m"], "density": env["water_density_kg_m3"] / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": soil["normal_stiffness_n_m_m2"] / 1000.0,
                                     "shear": soil["shear_stiffness_n_m_m2"] / 1000.0}},
            "waves": {"trains": [{"name": train.get("name", f"Wave {index}"),
                                  "type": "dean_stream", "height": train["height_m"],
                                  "period": train["period_s"],
                                  "direction": train["direction_deg"], "stream_order": 5}
                                 for index, train in enumerate(env["wave_trains"], 1)]},
            "current": {"speed": current["surface_speed_m_s"],
                        "direction": current["direction_deg"]},
            "wind": {"speed": 0, "direction": 0},
            "raw_properties": {"VerticalCurrentVariationMethod": "Power law",
                               "CurrentSpeedAtSeabed": current["seabed_speed_m_s"],
                               "CurrentExponent": current["exponent"]},
        },
        "riser": {
            "vessel": {"name": end_a["host_name"], "type_name": "Vessel Type1",
                       "position": list(end_a["host_position_m"]),
                       "orientation": [0, 0, end_a["host_heading_deg"]]},
            "line_types": line_types,
            "drag_tables": drag_tables,
            "buoys": buoys,
            "lines": [{
                "name": "Flexible jumper",
                "configuration": "free_hanging",
                "end_a": {"type": "vessel", "name": end_a["host_name"],
                          "position": list(end_a["position_on_host_m"]),
                          "azimuth": end_a["azimuth_deg"],
                          "declination": end_a["declination_deg"],
                          "bending_stiffness": stiffness[end_a["fixity"]]},
                "end_b": jumper_end_b,
                "sections": [{"line_type": names[s["line_type"]], "length": s["length_m"],
                              "segment_length": min(2.0, s["length_m"])}
                             for s in geometry["sections"]],
                "contents": {"density": materials["contents"]["density_kg_m3"] / 1000.0,
                             "pressure": materials["contents"]["pressure_pa"] / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }, *tower_lines],
        },
        "simulation": {"time_step": 0.1, "stages": [10, 60]},
    }


def to_modular_spec_shared_can(cases: list[dict[str, Any]], *,
                               tower: dict[str, Any] | None = None) -> dict[str, Any]:
    """Write several jumper cases to one tower can as one ``ProjectInputSpec``.

    Each case is written by ``to_modular_spec`` and the results are merged:
    one vessel, one environment, one can (with ``tower``, the free lumped
    buoy and its anchored tower lines, written once) and one line per jumper,
    named by the row's source line name. Only supplied jumpers contribute
    loads. The original A03 catalogue covers three of eight jumpers (Product
    N Out, Gas and Water). The other five loads are absent from that case.
    Product N In and Product S In are now catalogued, so five of eight can be
    supplied; Control N, Control S and Product S Out remain absent.
    The lumped-can equivalence and its stated zeros are unchanged.

    The cases must share the host (name, position after offset, heading), the
    environment and seabed, the load case and the End B can. Jumper line
    names must be non-empty text and unique ignoring case (OrcaFlex names are
    case-insensitive), and a line type name must carry one property set and
    one drag table (``merged_drag_tables``).
    """
    if not cases:
        raise ValueError("cases must not be empty")
    # OrcaFlex object names are case-insensitive.
    names = [case["sources"]["line_name"] for case in cases]
    if any(not isinstance(name, str) or not name for name in names):
        raise TypeError("jumper line names must be non-empty text")
    folded = [name.casefold() for name in names]
    for name, key in zip(names, folded):
        if folded.count(key) > 1:
            raise ValueError(f"duplicate jumper {name!r}: each jumper is written once")
    first = cases[0]
    host_keys = ("host_name", "host_position_m", "host_heading_deg")
    can_keys = ("buoy_name", "buoy_initial_position_m")
    for case in cases[1:]:
        name = case["sources"]["line_name"]
        a0, a1 = first["geometry"]["end_a"], case["geometry"]["end_a"]
        if any(a0[key] != a1[key] for key in host_keys):
            raise ValueError(f"jumper {name!r} is on another host or host position")
        b0, b1 = first["geometry"]["end_b"], case["geometry"]["end_b"]
        if any(b0.get(key) != b1.get(key) for key in can_keys):
            raise ValueError(f"jumper {name!r} ends on another can")
        if (case["environment"] != first["environment"] or case["soil"] != first["soil"]
                or case["load_case"] != first["load_case"]):
            raise ValueError(f"jumper {name!r} has another environment, seabed or load case")
    specs = [to_modular_spec(case, tower=tower) for case in cases]
    merged = specs[0]
    riser = merged["riser"]
    tower_types = [t for t in riser["line_types"] if not t["name"].startswith("lt")]
    tower_lines = riser["lines"][1:]
    jumper_types: dict[str, dict[str, Any]] = {}
    jumper_lines = []
    for name, spec in zip(names, specs):
        local: dict[str, str] = {}
        for entry in spec["riser"]["line_types"]:
            if not entry["name"].startswith("lt"):
                continue
            key = entry["description"]
            props = {k: v for k, v in entry.items() if k != "name"}
            if key in jumper_types:
                known = {k: v for k, v in jumper_types[key].items() if k != "name"}
                if known != props:
                    raise ValueError(f"line type {key!r} has two property sets")
            else:
                jumper_types[key] = {**props, "name": f"lt{len(jumper_types) + 1}"}
            local[entry["name"]] = jumper_types[key]["name"]
        line = spec["riser"]["lines"][0]
        line["name"] = name
        line["sections"] = [{**s, "line_type": local[s["line_type"]]}
                            for s in line["sections"]]
        jumper_lines.append(line)
    riser["line_types"] = [*jumper_types.values(), *tower_types]
    riser["drag_tables"] = merged_drag_tables(specs)
    riser["lines"] = [*jumper_lines, *tower_lines]
    load_case = first["load_case"]
    can = first["geometry"]["end_b"].get("buoy_name", "can")
    support = ("as a free lumped buoy on the anchored tower" if tower is not None
               else "held fixed at its initial position")
    merged["metadata"].update({
        "name": f"shared_can_{load_case['sea_state']}_x{_tag(load_case['vessel_offset_m'])}",
        "description": f"{len(cases)} flexible jumpers ({', '.join(names)}) to the "
                       f"{can} tower can {support}",
    })
    return merged
