"""Hybrid riser towers: cited catalogue, buoyancy hand checks and neutral cases.

The catalogue in ``data/hybrid_riser_towers/`` holds hybrid riser tower
configurations read from public examples, one citation per row. The first
row is the riser tower of the public OrcaFlex example A03 "Jumper to high
tower" (Orcina, OrcaFlex 11.6b), held as a converted copy in
``docs/domains/orcaflex/examples/modular/A03/``. The tower has a 40 m stacked
buoyancy can ('Top Can'), a 1270 m steel support pipe ('Tower') and four
production risers alongside it, in 1350 m of water. ``extract_row`` reads
the row back from those files (SI units, converted from te, te/m3 and kPa to
kg, kg/m3 and Pa), and a test keeps the catalogue row equal to its
extraction.

Hand checks (closed form, no solver):
- ``can_displaced_volume_m3`` and ``can_net_buoyancy_n``: the can's stacked
  cylinders, (rho V - M) g.
- ``line_submerged_weight_n_m``: (rho_s A_s + rho_c A_i - rho_w A_o) g for a
  homogeneous steel pipe with contents.
- ``tower_balance``: suspended weight of the support pipe and risers, the
  base uplift (net buoyancy less suspended weight) and the uplift ratio.

``expand_cases`` turns rows x sea states x riser contents densities into
solver-neutral case specs, and ``to_modular_spec`` writes one case as a
modular-generator ``ProjectInputSpec`` dictionary (m, te, kN): the can as one
lumped 6D buoy, the support pipe and risers as lines from the can to their
anchors, the case's wave trains and its power-law current. With ``jumpers``
(``data/flexible_jumpers`` rows hung from the same can) it also writes each
jumper from its host to the can, so the jumpers' loads act on the lumped can.
What the writer leaves out is named in ``MODULAR_BRIDGE_GAPS``. Nothing is run in a licensed
solver.

Limits:
- ``tower_balance`` leaves out the flexible jumpers hung from the can
  (catalogued separately, #7302) and any coating; ``tower_balance_with_jumpers``
  adds each jumper's vertical load on the can from an elastic catenary between
  its cited end positions (``jumper_can_load``), with the can at its initial
  position. ``can_static_offset`` moves the can until the jumpers' loads
  balance the tower and risers, taken as one elastic catenary bundle from
  their base (the can as a translating point). All three are static screens,
  not the static solution, which the solver finds.
- The base is the example's anchor point; base foundation, tether and
  flex-joint or stress-joint data are not given in the example and are
  recorded as not established.
- Normal drag is the first (subcritical) value of the example's Reynolds
  number drag table. Sea states other than the row's own and contents other
  than the row's own are parametric inputs, not site data.
"""

from __future__ import annotations

from copy import deepcopy
import json
import math
from urllib.parse import quote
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
from digitalmodel.riser_database.flexible_jumper_cases import _number, _point

DATABASE = "hybrid_riser_towers"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

# Standard acceleration of gravity, m/s2 (3rd CGPM, 1901; ISO 80000-3).
# A03 uses the SI units system and sets no g of its own. The OrcaFlex help
# (General data) says that selecting SI fixes g, but it does not print the
# value, so OrcaFlex's SI g is assumed here to be standard gravity.
STANDARD_GRAVITY = 9.80665

_CONNECTION = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
               "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
               "ConnectionzRelativeTo")
_SECTIONS = "LineType, Length, TargetSegmentLength"
_STIFFNESS = ("ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
              "ConnectionTwistingStiffness, ConnectionDamping")


def _include(source_dir: Path, name: str) -> Any:
    return yaml.safe_load((source_dir / "includes" / name).read_text(encoding="utf-8"))


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    return next(item for item in items if item["Name"] == name)


def _pipe(line: dict[str, Any], types: list[dict[str, Any]], tables: dict[str, list],
          can_name: str) -> dict[str, Any]:
    """Read a homogeneous pipe with torsion enabled and twist fixed at both ends.

    The A03 line runs from the named can to a seabed anchor. Both connection
    rows use the literal ``Infinity`` for fixed twist. Each row gives three
    coordinates (m) and explicit angles in degrees, with azimuth
    in [0, 360), declination in [0, 180] and any finite gamma. With torsion
    enabled, gamma sets the zero-torque orientation (Orcina, OrcaFlex help,
    "Line data: End connections", Orientation).

    Section lengths, OD, steel density and modulus are positive, 0 <= ID < OD,
    0 <= Poisson ratio <= 0.5, and contents density, drag and added mass are
    non-negative. All numbers must be finite real scalars including NumPy
    integers. Boolean, masked, null, complex, time and text values are
    refused for numeric fields. The YAML modulus can use exponent notation.
    """
    for key, name in (("Name", line["Name"]), ("can_name", can_name)):
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"{key} must be non-empty text")
    sections = line[_SECTIONS]
    if len({name for name, _length, _segment in sections}) != 1:
        raise ValueError("tower lines must have one line type")
    lt = _named(types, sections[0][0])
    if lt.get("Category") != "Homogeneous pipe":
        raise ValueError("tower lines must be homogeneous pipe")
    mode = line.get("LengthAndEndOrientations")
    if not isinstance(mode, str) or mode != "Explicit":
        raise ValueError(f"{line['Name']}: LengthAndEndOrientations must be Explicit")
    connections = line.get(_CONNECTION)
    # A03 includes the release-stage cell even when blank. A shortened row
    # could shift that cell into ConnectionGamma or shift an angle into Z.
    if (not isinstance(connections, list) or len(connections) != 2
            or any(not isinstance(row, list) or len(row) < 8 for row in connections)):
        raise ValueError(f"{line['Name']}: expected two complete connection rows with ConnectionGamma")
    top, bottom = connections
    if not isinstance(top[0], str) or top[0] != can_name:
        raise ValueError("tower line End A must be on the buoyancy can")
    if not isinstance(bottom[0], str) or bottom[0] != "Anchored":
        raise ValueError("tower line End B must be Anchored")
    orientations = {}
    for key, row in (("top_orientation_deg", top), ("base_orientation_deg", bottom)):
        orientations[key] = {
            "azimuth": validate.in_range("ConnectionAzimuth", row[4], 0, 360, high_inclusive=False),
            "declination": validate.in_range("ConnectionDeclination", row[5], 0, 180),
            "gamma": validate.finite("ConnectionGamma", row[6]),
        }
    ends = line.get(_STIFFNESS, [])
    if (line.get("IncludeTorsion") is not True or not isinstance(ends, list) or len(ends) != 2
            or any(not isinstance(end, list) or len(end) < 3 or not isinstance(end[2], str)
                   or end[2] != "Infinity" for end in ends)):
        raise ValueError(f"{line['Name']}: expected fixed twist at both ends")
    od = validate.positive("OD", lt["OD"])
    cd = lt["Cdn"]
    if isinstance(cd, str):
        if cd not in tables:
            raise ValueError(f"unknown Cdn drag table {cd!r}")
        cd = tables[cd][0][1]
    return {
        "line_name": line["Name"],
        "line_type": lt["Name"],
        "end_twist": "fixed",
        **orientations,
        "outer_diameter_m": od,
        "inner_diameter_m": validate.in_range("ID", lt["ID"], 0, od, high_inclusive=False),
        "steel_density_kg_m3": validate.positive("MaterialDensity", lt["MaterialDensity"]) * 1000.0,
        "youngs_modulus_pa": validate.positive("E", _number(lt["E"])) * 1000.0,
        "poisson_ratio": validate.in_range("PoissonRatio", lt["PoissonRatio"], 0, 0.5),
        "normal_drag_coefficient": validate.non_negative("Cdn", cd),
        "normal_added_mass_coefficient": validate.non_negative("Can", lt["Can"]),
        "length_m": sum(validate.positive("Length", length) for _, length, _ in sections),
        "contents_density_kg_m3": validate.non_negative(
            "ContentsDensity", line["ContentsDensity"]) * 1000.0,
        "top_on_can_m": _point("top_on_can_m", top[1:4]),
        "base_position_m": _point("base_position_m", bottom[1:4]),
        "base_z_relative_to": "seabed",
    }


def extract_row(source_dir: str | Path, can_name: str, tower_line: str,
                riser_lines: Iterable[str]) -> dict[str, Any]:
    """Read the catalogue fields of one example riser tower, in SI units."""
    source_dir = Path(source_dir)
    general = _include(source_dir, "01_general.yml")["General"]
    if general.get("UnitsSystem") != "SI":
        raise ValueError("extract_row reads SI examples only")
    env = _include(source_dir, "03_environment.yml")["Environment"]
    if env.get("SeabedType") != "Flat":
        raise ValueError("extract_row reads flat seabeds only")
    if any(wave.get("WaveType") != "Dean stream" for wave in env["WaveTrains"]):
        raise ValueError("extract_row supports only WaveType Dean stream")
    if (env.get("CurrentModel") != "Variation scheme"
            or env.get("VerticalCurrentVariationMethod") != "Power law"):
        raise ValueError("extract_row supports only power-law current in a variation scheme")
    riser_lines = list(riser_lines)
    if not riser_lines or len(set(riser_lines)) != len(riser_lines) or tower_line in riser_lines:
        raise ValueError("tower and riser line names must be unique with at least one riser")
    can = _named(_include(source_dir, "08_buoys.yml")["6DBuoys"], can_name)
    if can["BuoyType"] != "Spar buoy":
        raise ValueError("the buoyancy can must be a spar buoy")
    lines = _include(source_dir, "07_lines.yml")["Lines"]
    types = _include(source_dir, "05_line_types.yml")["LineTypes"]
    var = _include(source_dir, "02_var_data.yml").get("VariableData", {})
    tables = {item["Name"]: item["IndependentValue, DependentValue"]
              for item in var.get("Dragcoefficient", [])}
    cylinders = [{
        "outer_diameter_m": float(c["CylinderOuterDiameter"]),
        "inner_diameter_m": float(c["CylinderInnerDiameter"]),
        "length_m": float(c["CylinderLength"]),
        "drag_area_normal_axial_m2": [float(v) for v in c["DragArea"]],
        "drag_coefficient_normal_axial": [float(v) for v in c["DragForceCoefficient"]],
        "added_mass_coefficient_normal_axial": [float(v) for v in c["AddedMassForceCoefficient"]],
    } for c in can["Cylinders"]]
    return {
        "water_depth_m": float(env["SeabedOriginDepth"]),
        "buoyancy_can": {
            "mass_kg": float(can["Mass"]) * 1000.0,
            "moments_of_inertia_kg_m2": [float(v) * 1000.0 for v in can["MomentsOfInertia"]],
            "centre_of_mass_m": [float(v) for v in can["CentreOfMass"]],
            "stack_base_centre_m": [float(v) for v in can["StackBaseCentre"]],
            "initial_position_m": [float(v) for v in can["InitialPosition"]],
            "cylinders": cylinders,
        },
        "tower": _pipe(_named(lines, tower_line), types, tables, can_name),
        "risers": [_pipe(_named(lines, name), types, tables, can_name) for name in riser_lines],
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


def load_tower_rows(directory: str | Path = DATABASE_DIR, *,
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
        for cylinder in row["buoyancy_can"]["cylinders"]:
            if cylinder["inner_diameter_m"] >= cylinder["outer_diameter_m"]:
                raise CatalogueValidationError("cylinder inner diameter must be below outer")
        declared = row["riser_lines"]
        actual = [r["line_name"] for r in row["risers"]]
        if (len(set(declared)) != len(declared) or sorted(actual) != sorted(declared)
                or row["tower_line"] in declared or row["tower_line"] != row["tower"]["line_name"]):
            raise CatalogueValidationError("tower and riser names must be unique and match the row")
        for pipe in [row["tower"], *row["risers"]]:
            if pipe["inner_diameter_m"] >= pipe["outer_diameter_m"]:
                raise CatalogueValidationError("pipe inner diameter must be below outer")
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def can_displaced_volume_m3(row: dict[str, Any]) -> float:
    """Displaced volume of the can's stacked cylinders, pi (OD^2 - ID^2) L / 4, m3."""
    return sum(math.pi / 4 * (c["outer_diameter_m"] ** 2 - c["inner_diameter_m"] ** 2)
               * c["length_m"] for c in row["buoyancy_can"]["cylinders"])


def can_net_buoyancy_n(row: dict[str, Any]) -> float:
    """Net upward force of the fully submerged can, (rho V - M) g, N."""
    rho = row["source_environment"]["water_density_kg_m3"]
    return (rho * can_displaced_volume_m3(row) - row["buoyancy_can"]["mass_kg"]) * STANDARD_GRAVITY


def line_submerged_weight_n_m(pipe: dict[str, Any], water_density_kg_m3: float,
                              contents_density_kg_m3: float | None = None) -> float:
    """Weight in water per unit length of a steel pipe with contents, N/m."""
    od = validate.positive("outer_diameter_m", pipe["outer_diameter_m"])
    id_ = validate.in_range("inner_diameter_m", pipe["inner_diameter_m"], 0, od,
                            high_inclusive=False)
    if "length_m" in pipe:
        validate.positive("length_m", pipe["length_m"])
    rho_c = validate.non_negative("contents_density_kg_m3", pipe["contents_density_kg_m3"]
                                  if contents_density_kg_m3 is None else contents_density_kg_m3)
    water_density_kg_m3 = validate.positive("water_density_kg_m3", water_density_kg_m3)
    steel = math.pi / 4 * (od**2 - id_**2)
    return (validate.positive("steel_density_kg_m3", pipe["steel_density_kg_m3"]) * steel
            + rho_c * math.pi / 4 * id_**2
            - water_density_kg_m3 * math.pi / 4 * od**2) * STANDARD_GRAVITY


def tower_balance(row: dict[str, Any],
                  riser_contents_density_kg_m3: float | None = None) -> dict[str, float | str | None]:
    """Suspended weight, base uplift and uplift ratio of the tower, N.

    The support pipe keeps its own contents; ``riser_contents_density_kg_m3``
    replaces the risers' contents when given. Jumpers are excluded.
    The ratio is undefined (None) for nonpositive suspended weight.
    """
    rho = row["source_environment"]["water_density_kg_m3"]
    suspended = line_submerged_weight_n_m(row["tower"], rho) * row["tower"]["length_m"]
    for riser in row["risers"]:
        suspended += (line_submerged_weight_n_m(riser, rho, riser_contents_density_kg_m3)
                      * riser["length_m"])
    buoyancy = can_net_buoyancy_n(row)
    return {"can_net_buoyancy_n": buoyancy, "suspended_weight_n": suspended,
            "base_uplift_n": buoyancy - suspended,
            "uplift_ratio": buoyancy / suspended if suspended > 0 else None,
            "basis": "static screen; jumpers, coating and base foundation excluded"}


def _positive_trains(trains: list[dict[str, Any]]) -> list[dict[str, Any]]:
    if not trains:
        raise ValueError("a parametric sea state needs at least one wave train")
    result = []
    for index, train in enumerate(trains):
        for key in ("height_m", "period_s"):
            value = train[key]
            if isinstance(value, bool) or not math.isfinite(value) or value <= 0:
                raise ValueError(f"wave {key} must be finite and positive")
        if not math.isfinite(train["direction_deg"]):
            raise ValueError("wave direction_deg must be finite")
        result.append({"name": f"train{index + 1}", "type": "dean_stream",
                       "height_m": float(train["height_m"]), "period_s": float(train["period_s"]),
                       "direction_deg": float(train["direction_deg"])})
    return result


def expand_cases(rows: list[dict[str, Any]], *, sea_states: list[dict[str, Any]],
                 riser_contents_kg_m3: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x sea states x riser contents densities into neutral cases.

    ``sea_states`` items have a ``name``; ``source`` takes the row's own wave
    trains, any other name needs ``trains`` (``height_m``, ``period_s``,
    ``direction_deg``, Dean stream). The row's current and source status are carried.
    """
    contents = list(riser_contents_kg_m3)
    if not contents:
        raise ValueError("riser_contents_kg_m3 must not be empty")
    for value in contents:
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value < 0):
            raise ValueError("riser_contents_kg_m3 must be finite and non-negative")
    if len(set(contents)) != len(contents):
        raise ValueError("riser_contents_kg_m3 must be unique")
    if not sea_states:
        raise ValueError("sea_states must not be empty")
    names = [sea_state["name"] for sea_state in sea_states]
    if len(set(names)) != len(names):
        raise ValueError("sea state names must be unique")
    cases = []
    identifiers = set()
    for row in rows:
        env = row["source_environment"]
        status = row["status"]
        environment_source = f"{status}: row source environment"
        row_contents = {r["contents_density_kg_m3"] for r in row["risers"]}
        for sea_state in sea_states:
            if sea_state["name"] == "source":
                trains = env["wave_trains"]
                wave_source = environment_source
            else:
                trains = _positive_trains(sea_state.get("trains") or [])
                wave_source = "parametric input, not site data"
            for density in contents:
                density = float(density)
                risers = [{**r, "contents_density_kg_m3": density} for r in row["risers"]]
                name = quote(sea_state["name"], safe="").replace(".", "%2E")
                tag = repr(density).removesuffix(".0").replace(".", "p")
                case_id = f"{row['id']}_{name}_c{tag}"
                if case_id in identifiers:
                    raise ValueError(f"duplicate case_id {case_id}")
                identifiers.add(case_id)
                cases.append(deepcopy({
                    "case_id": case_id,
                    "geometry": {"type": "hybrid_riser_tower", "tower_type": row["tower_type"],
                                 "can_name": row["can_name"],
                                 "buoyancy_can": row["buoyancy_can"],
                                 "tower": row["tower"], "risers": risers},
                    "environment": {"water_depth_m": row["water_depth_m"],
                                    "water_density_kg_m3": env["water_density_kg_m3"],
                                    "wave_trains": trains, "wave_source": wave_source,
                                    "current": env["current"],
                                    "current_source": environment_source},
                    "soil": "not established: base foundation not given in the source",
                    "load_case": {"type": "regular_wave_trains", "sea_state": sea_state["name"],
                                  "riser_contents_density_kg_m3": density,
                                  "contents_source": (f"{status}: row contents"
                                                      if row_contents == {density}
                                                      else "parametric input")},
                    "hand_checks": tower_balance(row, density),
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "status": status, "source_class": row["citation"]["source_class"],
                                "source_dir": row["source_dir"], "gaps": row["gaps"]},
                }))
    return cases


BRIDGE_KEYS = ("axial_drag_coefficient", "segment_length_m",
               "end_bending_stiffness_kn_m_per_rad", "seabed_normal_stiffness_kn_m_m2",
               "seabed_shear_stiffness_kn_m_m2")

MODULAR_BRIDGE_GAPS = (
    "the three catalogued A03 jumpers (Product N Out, Gas, Water) supply only three of eight "
    "loads. This subset omits Control N, Product N In, Product S In, Control S and Product S Out",
    "the stacked spar-buoy cylinders of the can are written as one lumped buoy: total volume, "
    "height, normal and axial drag areas, one drag and one added-mass coefficient per axis; "
    "the distribution of drag and added mass along the can and its moments are not carried",
    "without ``jumpers`` the flexible jumpers hung from the can and the host they run to are "
    "not written (catalogued separately, #7302); the riser schema needs a vessel, so an "
    "unconnected vessel with no motion is written at the origin",
    "with ``jumpers`` the jumpers' host is written at its cited position and heading with no "
    "motion and not in statics (host motions and offsets are not carried); each jumper keeps "
    "its cited line types, sections, end fixity and contents, while its own cited environment "
    "is replaced by the case's environment",
    "normal drag is the row's single (subcritical) value; the example's Reynolds number "
    "drag table is not carried; axial drag is a caller input",
    "wave trains carry type, height, period and direction; the example's stream function "
    "orders are not carried",
    "end bending stiffness at the can and the anchor is one caller input (the example uses "
    "infinite stiffness); base foundation and tether are not established",
    "the writer omits A03's four Around relationships for the clamps that hold each riser "
    "1 m from the tower centreline",
    "the writer omits A03's four Outside relationships for possible contact between the "
    "risers and the tower core",
    "static equilibrium is not run (no OrcaFlex licence); the can starts at the example's "
    "initial position",
)


def _bridge(bridge: Any) -> dict[str, float]:
    if not isinstance(bridge, dict):
        raise ValueError("bridge must be a mapping")
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    extra = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or extra:
        raise ValueError(f"bridge: missing {missing}, unknown {extra}; no value is defaulted")
    b = {k: validate.non_negative(k, bridge[k]) for k in BRIDGE_KEYS if k != "segment_length_m"}
    b["segment_length_m"] = validate.in_range(
        "segment_length_m", bridge["segment_length_m"], 0, 50, low_inclusive=False)
    return b


def _lumped_can(can: dict[str, Any], name: str) -> dict[str, Any]:
    """One lumped buoy from the stacked cylinders (OrcaFlex units: te, te.m2).

    Accepted domain: a non-empty list of cylinders, each with real, finite
    ``length_m`` > 0, ``outer_diameter_m`` > 0 and ``inner_diameter_m`` >= 0
    with a positive displaced area. Drag areas and coefficients and added
    mass coefficients are non-negative normal/axial pairs. The named can
    has positive mass, three non-negative inertias and three coordinates
    per position. All values must be finite reals, including NumPy integers.
    Booleans, masked entries, nulls, complex, time and text values are refused.
    """
    if not isinstance(name, str) or not name.strip():
        raise ValueError("can name must be non-empty text")
    if not isinstance(can["cylinders"], list) or not can["cylinders"]:
        raise ValueError("cylinders must be a non-empty list")
    cylinders = []
    for c in can["cylinders"]:
        cylinder = {
            "length_m": validate.positive("length_m", c["length_m"]),
            "outer_diameter_m": validate.positive("outer_diameter_m", c["outer_diameter_m"]),
            "inner_diameter_m": validate.non_negative("inner_diameter_m", c["inner_diameter_m"]),
        }
        for key in ("drag_area_normal_axial_m2", "drag_coefficient_normal_axial",
                    "added_mass_coefficient_normal_axial"):
            pair = validate.non_negative_values(key, c[key])
            if pair.shape != (2,):
                raise ValueError(f"{key} must hold a normal and an axial value")
            cylinder[key] = pair.tolist()
        cylinders.append(cylinder)
    for key in ("drag_coefficient_normal_axial", "added_mass_coefficient_normal_axial"):
        if len({tuple(c[key]) for c in cylinders}) != 1:
            raise ValueError(f"the cylinders differ in {key}: one lumped buoy holds one value "
                             "per axis")
    first = cylinders[0]
    base = _point("stack_base_centre_m", can["stack_base_centre_m"])
    inertia = validate.non_negative_values("moments_of_inertia_kg_m2",
                                           can["moments_of_inertia_kg_m2"])
    if inertia.shape != (3,):
        raise ValueError("moments_of_inertia_kg_m2 must hold three values")
    height = volume = first_moment = 0.0
    # OrcaFlex numbers spar cylinders backwards along the stack axis: the
    # first listed is at the top, the last listed sits on the stack base.
    for cylinder in reversed(cylinders):
        length = cylinder["length_m"]
        area = math.pi / 4 * (cylinder["outer_diameter_m"] ** 2 - cylinder["inner_diameter_m"] ** 2)
        if area <= 0:
            raise ValueError("can cylinder must have positive displaced area")
        displaced = area * length
        first_moment += displaced * (base[2] + height + length / 2)
        volume += displaced
        height += length
    normal = sum(c["drag_area_normal_axial_m2"][0] for c in cylinders)
    axial = sum(c["drag_area_normal_axial_m2"][1] for c in cylinders)
    cd_n, cd_a = first["drag_coefficient_normal_axial"]
    ca_n, ca_a = first["added_mass_coefficient_normal_axial"]
    return {
        "name": name, "connection": "Free",
        "position": _point("initial_position_m", can["initial_position_m"]),
        "mass": validate.positive("mass_kg", can["mass_kg"]) / 1000.0,
        "moments_of_inertia": (inertia / 1000.0).tolist(),
        "centre_of_mass": _point("centre_of_mass_m", can["centre_of_mass_m"]),
        "volume": volume,
        "height": height,
        "centre_of_volume": [base[0], base[1], first_moment / volume],
        "drag_area": [normal, normal, axial],
        "drag_coefficient": [cd_n, cd_n, cd_a],
        "added_mass_coefficient": [ca_n, ca_n, ca_a],
    }


def _line_type(pipe: dict[str, Any], b: dict[str, float]) -> dict[str, Any]:
    """Homogeneous pipe with a named type, 0 <= ID < OD (m), positive steel
    density (kg/m3) and modulus (Pa), Poisson ratio in [0, 0.5] and
    non-negative drag and added mass coefficients, including axial drag
    from the bridge. All numeric inputs must be finite real scalars.
    """
    if not isinstance(pipe["line_type"], str) or not pipe["line_type"].strip():
        raise ValueError("line_type must be non-empty text")
    od = validate.positive("outer_diameter_m", pipe["outer_diameter_m"])
    id_ = validate.in_range("inner_diameter_m", pipe["inner_diameter_m"], 0, od,
                            high_inclusive=False)
    e = validate.positive("youngs_modulus_pa", pipe["youngs_modulus_pa"])
    nu = validate.in_range("poisson_ratio", pipe["poisson_ratio"], 0, 0.5)
    rho = validate.positive("steel_density_kg_m3", pipe["steel_density_kg_m3"])
    steel = math.pi / 4 * (od**2 - id_**2)
    ei = e * math.pi / 64 * (od**4 - id_**4)
    return {
        "name": pipe["line_type"], "outer_diameter": od, "inner_diameter": id_,
        "mass_per_length": rho * steel / 1000.0,
        "bending_stiffness": ei / 1000.0, "axial_stiffness": e * steel / 1000.0,
        "torsional_stiffness": ei / (1.0 + nu) / 1000.0, "poisson_ratio": nu,
        "drag_coefficient": validate.non_negative("normal_drag_coefficient",
                                                  pipe["normal_drag_coefficient"]),
        "added_mass_coefficient": validate.non_negative("normal_added_mass_coefficient",
                                                        pipe["normal_added_mass_coefficient"]),
        "axial_drag_coefficient": validate.non_negative("axial_drag_coefficient",
                                                        b["axial_drag_coefficient"]),
    }


def _jumper_part(case: dict[str, Any], jumpers: list[dict[str, Any]], can: dict[str, Any],
                 tower_names: set[str]) -> tuple[dict[str, Any], list[dict], list[dict]]:
    """Host vessel, line types and lines of the jumpers hung from the case's can."""
    from digitalmodel.riser_database import flexible_jumper_cases as fj

    if not jumpers:
        raise ValueError("no jumper given; omit jumpers to write the tower alone")
    source_dir = case["sources"]["source_dir"]
    env = case["environment"]
    host_keys = ("host_name", "host_position_m", "host_heading_deg")
    first = jumpers[0]["end_a"]
    names: set[str] = set()
    for row in jumpers:
        name = row["line_name"]
        if (row["end_b"].get("buoy_name") != can["name"]
                or row["end_b"].get("buoy_initial_position_m") != can["position"]
                or row["source_dir"] != source_dir):
            raise ValueError(f"jumper {name!r} does not hang from can {can['name']!r} "
                             f"of {source_dir!r}")
        if any(row["end_a"][key] != first[key] for key in host_keys):
            raise ValueError(f"jumper {name!r} is on another host or host position")
        if row["water_depth_m"] != env["water_depth_m"]:
            raise ValueError(f"jumper {name!r} water depth {row['water_depth_m']} m differs from "
                             f"the case's {env['water_depth_m']} m")
        if name in names or name in tower_names:
            raise ValueError(f"line {name!r} is written once: jumper names must be unique "
                             "and differ from the tower lines")
        names.add(name)
    cases = fj.expand_cases(jumpers, sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])
    line_types: dict[str, dict[str, Any]] = {}
    lines = []
    for row, jumper_case in zip(jumpers, cases):
        spec = fj.to_modular_spec(jumper_case)
        local: dict[str, str] = {}
        for entry in spec["riser"]["line_types"]:
            props = {k: v for k, v in entry.items() if k != "name"}
            key = entry["description"]
            if key in line_types:
                if {k: v for k, v in line_types[key].items() if k != "name"} != props:
                    raise ValueError(f"jumper line type {key!r} has two property sets")
            else:
                line_types[key] = {**props, "name": f"jumper{len(line_types) + 1}"}
            local[entry["name"]] = line_types[key]["name"]
        line = spec["riser"]["lines"][0]
        end_b = line["end_b"]
        line["name"] = row["line_name"]
        line["end_b"] = {"type": "buoy", "name": can["name"],
                         "position": list(row["end_b"]["position_on_buoy_m"]),
                         "azimuth": end_b["azimuth"], "declination": end_b["declination"],
                         "bending_stiffness": end_b["bending_stiffness"]}
        line["sections"] = [{**s, "line_type": local[s["line_type"]]} for s in line["sections"]]
        lines.append(line)
    vessel = {"name": first["host_name"], "position": list(first["host_position_m"]),
              "orientation": [0, 0, first["host_heading_deg"]],
              "primary_motion": "None", "superimposed_motion": "None",
              "included_in_statics": "None"}
    return vessel, list(line_types.values()), lines


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any],
                    jumpers: Iterable[dict[str, Any]] | None = None) -> dict[str, Any]:
    """Write one case of :func:`expand_cases` as a modular-generator spec dict.

    Units out are OrcaFlex units: m, te, kN. Line type mass per length is the
    steel mass ``rho_s pi (OD^2 - ID^2) / 4``; the contents density is set on
    each line, so the written weight in water equals
    :func:`line_submerged_weight_n_m`. ``EA = E A_s``,
    ``EI = E pi (OD^4 - ID^4) / 64`` and ``GJ = EI / (1 + nu)``.
    The tower and risers require ``end_twist="fixed"`` at both ends, as in
    A03 ``07_lines.yml``. The bending override leaves the twist restraint and
    the separate zero-moment orientations of the can and anchor intact.

    Args:
        case: A named case from :func:`expand_cases` with a lumped can as in
            :func:`_lumped_can` and pipes as in :func:`_line_type`. Each
            pipe has positive length (m), two position triples (m) and
            non-negative contents density (kg/m3). Both ``top_orientation_deg``
            and ``base_orientation_deg`` require azimuth in [0, 360),
            declination in [0, 180] and finite gamma, all in degrees.
            Water depth, water density, Dean wave heights and periods and
            the power-law exponent are positive. Current speeds are non-negative.
            Directions are finite degrees. All numeric inputs must be finite reals
            (including NumPy integers). Booleans, masked entries, nulls,
            complex numbers, time values and text are refused.
        bridge: Every key of ``BRIDGE_KEYS``: line axial drag coefficient,
            target segment length (m), end bending stiffness at the can and
            the anchor (kN.m/rad), seabed normal and shear stiffness
            (kN/m/m2). Each is finite and non-negative, the segment length
            positive and at most 50 m. No value is defaulted.
        jumpers: Optional ``data/flexible_jumpers`` rows
            (:func:`~digitalmodel.riser_database.flexible_jumper_cases.load_jumper_rows`)
            whose End B hangs from this case's can in the same source model.
            Each is written by
            :func:`~digitalmodel.riser_database.flexible_jumper_cases.to_modular_spec`
            and re-ended on the lumped can at its cited connection, so every
            jumper's load acts on the can. The rows share one host, which is
            written at its cited position and heading with no motion, and the
            case's water depth. Jumper lines come first, then the tower lines.

    Raises:
        ValueError: A bridge key is missing, unknown or out of range, a pipe
            lacks fixed twist, end angles or a seabed anchor, the can's cylinders
            differ in drag or added-mass coefficients, or a jumper does not
            hang from this can, is on another host, has another water depth
            or repeats a line name, or ``jumpers`` is empty.
    """
    b = _bridge(bridge)
    geometry, env = case["geometry"], case["environment"]
    if not isinstance(case["case_id"], str) or not case["case_id"].strip():
        raise ValueError("case_id must be non-empty text")
    pipes = [geometry["tower"], *geometry["risers"]]
    line_types: dict[str, dict[str, Any]] = {}
    lines = []
    connection = {"bending_stiffness": b["end_bending_stiffness_kn_m_per_rad"],
                  "twisting_stiffness": math.inf}
    for pipe in pipes:
        if not isinstance(pipe["line_name"], str) or not pipe["line_name"].strip():
            raise ValueError("line_name must be non-empty text")
        if not isinstance(pipe["base_z_relative_to"], str) or pipe["base_z_relative_to"] != "seabed":
            raise ValueError(f"{pipe['line_name']}: the base must be anchored on the seabed")
        if not isinstance(pipe.get("end_twist"), str) or pipe["end_twist"] != "fixed":
            raise ValueError(f"{pipe['line_name']}: end_twist must be fixed at both ends")
        orientations = {}
        for key in ("top_orientation_deg", "base_orientation_deg"):
            angles = pipe.get(key)
            if not isinstance(angles, dict) or set(angles) != {"azimuth", "declination", "gamma"}:
                raise ValueError(f"{key} must contain azimuth, declination and gamma")
            orientations[key] = {
                "azimuth": validate.in_range(f"{key}.azimuth", angles["azimuth"], 0, 360,
                                             high_inclusive=False),
                "declination": validate.in_range(f"{key}.declination", angles["declination"], 0, 180),
                "gamma": validate.finite(f"{key}.gamma", angles["gamma"]),
            }
        lt = _line_type(pipe, b)
        if line_types.setdefault(lt["name"], lt) != lt:
            raise ValueError(f"line type {lt['name']!r} has two different property sets")
        length = validate.positive("length_m", pipe["length_m"])
        density = validate.non_negative("contents_density_kg_m3", pipe["contents_density_kg_m3"])
        lines.append({
            "name": pipe["line_name"], "configuration": "free_hanging",
            "end_a": {**connection, **orientations["top_orientation_deg"],
                      "type": "buoy", "name": geometry["can_name"],
                      "position": _point("top_on_can_m", pipe["top_on_can_m"])},
            "end_b": {**connection, **orientations["base_orientation_deg"], "type": "anchor",
                      "position": _point("base_position_m", pipe["base_position_m"])},
            "sections": [{"line_type": lt["name"], "length": length,
                          "segment_length": min(b["segment_length_m"], length)}],
            "contents": {"density": density / 1000.0},
            "include_torsion": True,
        })
    current = env["current"]
    if not isinstance(current["profile"], str) or current["profile"] != "power_law":
        raise ValueError(f"current profile {current['profile']!r} is not written; power_law only")
    surface = validate.non_negative("surface_speed_m_s", current["surface_speed_m_s"])
    seabed = validate.non_negative("seabed_speed_m_s", current["seabed_speed_m_s"])
    trains = []
    for train in env["wave_trains"]:
        if not isinstance(train["name"], str) or not train["name"].strip():
            raise ValueError("wave train name must be non-empty text")
        if not isinstance(train["type"], str) or train["type"] != "dean_stream":
            raise ValueError("expected a dean_stream wave train")
        trains.append({"name": train["name"], "type": train["type"],
                       "height": validate.positive("height_m", train["height_m"]),
                       "period": validate.positive("period_s", train["period_s"]),
                       "direction": validate.finite("direction_deg", train["direction_deg"])})
    can = _lumped_can(geometry["buoyancy_can"], geometry["can_name"])
    vessel = {"name": "Host", "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0],
              "primary_motion": "None", "superimposed_motion": "None",
              "included_in_statics": "None"}
    jumper_types: list[dict[str, Any]] = []
    jumper_lines: list[dict[str, Any]] = []
    if jumpers is not None:
        vessel, jumper_types, jumper_lines = _jumper_part(
            case, list(jumpers), can, {line["name"] for line in lines})
        clash = {lt["name"] for lt in jumper_types} & set(line_types)
        if clash:
            raise ValueError(f"line type names {sorted(clash)} are used by tower and jumpers")
    return {
        "metadata": {"name": case["case_id"], "description": "Hybrid riser tower",
                     "structure": "riser", "operation": "production",
                     "project": "Hybrid riser tower cases (#7295)", "version": "1.0"},
        "environment": {
            "water": {"depth": validate.positive("water_depth_m", env["water_depth_m"]),
                      "density": validate.positive("water_density_kg_m3",
                                                   env["water_density_kg_m3"]) / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": b["seabed_normal_stiffness_kn_m_m2"],
                                     "shear": b["seabed_shear_stiffness_kn_m_m2"]}},
            "waves": {"trains": trains},
            "current": {"speed": surface,
                        "direction": validate.finite("direction_deg", current["direction_deg"])},
            "wind": {"speed": 0, "direction": 0},
            "raw_properties": {"VerticalCurrentVariationMethod": "Power law",
                               "CurrentSpeedAtSurface": surface,
                               "CurrentSpeedAtSeabed": seabed,
                               "CurrentExponent": validate.positive("exponent", current["exponent"])},
        },
        "riser": {
            "vessel": vessel,
            "line_types": [*jumper_types, *line_types.values()],
            "buoys": [can],
            "lines": [*jumper_lines, *lines],
        },
    }


def _elastic_catenary_ends(H: float, v0: float, w: float, length: float, ea: float
                           ) -> tuple[float, float]:
    """Span and rise of an elastic catenary (Irvine, Cable Structures, 1981), m.

    The end equations are those of the elastic catenary with both supports
    fixed; the book's equation number is not cited because it has not been
    confirmed against the published text.

    ``H`` is the horizontal tension and ``v0`` the vertical tension component
    at End A (positive up the line); the vertical component at arc length
    ``s`` of the unstretched line is ``v0 + w s``.

    Accepted domain (``digitalmodel.common.validate``): ``H``, ``w``,
    ``length`` and ``ea`` real, finite and positive; ``v0`` real and finite.
    Booleans, NaN, infinities, None, complex, text, datetime and timedelta
    values are refused.
    """
    H = validate.positive("horizontal_tension_n", H)
    v0 = validate.finite("vertical_tension_end_a_n", v0)
    w = validate.positive("submerged_weight_n_m", w)
    length = validate.positive("length_m", length)
    ea = validate.positive("axial_stiffness_n", ea)
    v1 = v0 + w * length
    span = H * length / ea + H / w * (math.asinh(v1 / H) - math.asinh(v0 / H))
    rise = (w * length**2 / (2.0 * ea) + v0 * length / ea
            + H / w * (math.hypot(1.0, v1 / H) - math.hypot(1.0, v0 / H)))
    return span, rise


def jumper_can_load(jumper: dict[str, Any],
                    contents_density_kg_m3: float | None = None, *,
                    can_shift_m: Iterable[float] | None = None) -> dict[str, Any]:
    """Static load of one flexible jumper on the can, from an elastic catenary, N.

    ``jumper`` is a ``data/flexible_jumpers`` row whose End B hangs from the
    can. The line hangs between the row's End A and End B positions
    (:func:`digitalmodel.riser_database.flexible_jumper_cases.end_positions_m`,
    the can at its initial position) in the vertical plane through them, with
    the submerged weight per metre ``w`` of
    :func:`~digitalmodel.riser_database.flexible_jumper_cases.submerged_weight_n_m`
    and the line type's axial stiffness ``EA``. With span ``h``, rise
    ``v = z_B - z_A`` and unstretched length ``L``, the inextensible catenary
    (``sqrt(L^2 - v^2) = 2 a sinh(h / (2 a))``, ``a = H / w``) seeds a Newton
    solution of the elastic catenary end equations (Irvine, Cable Structures,
    1981, the elastic catenary with both supports fixed) for the horizontal
    tension ``H`` and the vertical tension ``V_A`` at End A. The vertical load
    on the can is ``V_A + w L``, positive downward on the can.

    ``can_shift_m`` translates End B by the can's displacement from its
    initial position (no rotation of the can), as used by
    :func:`can_static_offset`. ``horizontal_direction_on_can`` is the plan
    unit vector of the jumper's horizontal pull on the can, from End B
    towards End A.

    Refuses a line of more than one line type, a non-positive submerged
    weight and a line no longer than its chord. Bending stiffness and current
    are not carried.
    """
    from digitalmodel.riser_database.flexible_jumper_cases import (
        end_positions_m,
        submerged_weight_n_m,
    )

    types = {s["line_type"] for s in jumper["sections"]}
    if len(types) != 1:
        raise ValueError(f"jumper {jumper['id']!r} has line types {sorted(types)}; "
                         "a single-type catenary is required")
    w = submerged_weight_n_m(jumper, contents_density_kg_m3=contents_density_kg_m3)
    if not w > 0:
        raise ValueError(f"jumper {jumper['id']!r} submerged weight {w:.3f} N/m is not positive")
    ea = validate.positive("axial_stiffness_n",
                           jumper["line_types"][next(iter(types))]["axial_stiffness_n"])
    length = sum(validate.positive("section length_m", s["length_m"]) for s in jumper["sections"])
    a_end, b_end = end_positions_m(jumper)
    position = "at its initial position"
    if can_shift_m is not None:
        shift = [validate.finite("can_shift_m", value) for value in can_shift_m]
        if len(shift) != 3:
            raise ValueError("can_shift_m must hold x, y and z")
        b_end = [b + d for b, d in zip(b_end, shift)]
        if any(shift):
            position = f"translated by {shift} m from its initial position"
    h = math.hypot(b_end[0] - a_end[0], b_end[1] - a_end[1])
    v = b_end[2] - a_end[2]
    if not h > 0:
        raise ValueError(f"jumper {jumper['id']!r} ends are vertically aligned; not handled")
    if not length > math.hypot(h, v) * (1.0 + 1e-9):
        raise ValueError(f"jumper {jumper['id']!r} length {length} m is not longer than its chord")
    target = math.sqrt(length**2 - v**2)
    # 2 a sinh(h / 2a) falls monotonically from infinity to h as a grows.
    lo, hi = h * 1e-6, h
    while 2.0 * hi * math.sinh(h / (2.0 * hi)) > target:
        hi *= 2.0
    while 2.0 * lo * math.sinh(min(h / (2.0 * lo), 700.0)) < target:
        lo /= 2.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if 2.0 * mid * math.sinh(h / (2.0 * mid)) > target:
            lo = mid
        else:
            hi = mid
    a = 0.5 * (lo + hi)
    x0 = h / 2.0 - a * math.asinh(v / (2.0 * a * math.sinh(h / (2.0 * a))))
    H, v0 = w * a, -w * a * math.sinh(x0 / a)
    for _ in range(100):
        fx, fz = _elastic_catenary_ends(H, v0, w, length, ea)
        rx, rz = fx - h, fz - v
        if abs(rx) < 1e-10 * h and abs(rz) < 1e-10 * max(h, abs(v)):
            break
        dh, dv = 1e-7 * H, 1e-7 * max(abs(v0), w * length)
        jx1, jz1 = _elastic_catenary_ends(H + dh, v0, w, length, ea)
        jx2, jz2 = _elastic_catenary_ends(H, v0 + dv, w, length, ea)
        j11, j21 = (jx1 - fx) / dh, (jz1 - fz) / dh
        j12, j22 = (jx2 - fx) / dv, (jz2 - fz) / dv
        det = j11 * j22 - j12 * j21
        step_h = (rx * j22 - rz * j12) / det
        step_v = (j11 * rz - j21 * rx) / det
        H = max(H - step_h, 0.5 * H)
        v0 -= step_v
    else:
        raise ValueError(f"jumper {jumper['id']!r}: elastic catenary did not converge")
    vertical_b = v0 + w * length
    peak = max(math.hypot(H, v0), math.hypot(H, vertical_b))
    return {"jumper_id": jumper["id"], "submerged_weight_n_m": w, "length_m": length,
            "axial_stiffness_n": ea, "span_m": h, "rise_m": v, "horizontal_tension_n": H,
            "horizontal_direction_on_can": [(a_end[0] - b_end[0]) / h,
                                            (a_end[1] - b_end[1]) / h],
            "vertical_load_on_can_n": vertical_b, "vertical_load_at_host_n": -v0,
            "vertical_load_on_can_inextensible_n": w * a * math.sinh((h - x0) / a),
            "peak_axial_strain": peak / ea,
            "basis": f"elastic catenary with the can {position}, bending stiffness and current excluded"}


def tower_balance_with_jumpers(row: dict[str, Any], jumpers: Iterable[dict[str, Any]],
                               riser_contents_density_kg_m3: float | None = None
                               ) -> dict[str, Any]:
    """:func:`tower_balance` with the vertical loads of the jumpers hung from the can.

    Every jumper must hang from this row's can (``end_b.buoy_name`` equal to
    ``can_name``) in the same source model (``source_dir``). Each jumper's
    vertical load on the can (:func:`jumper_can_load`) is added to the
    suspended weight; the jumpers keep their own contents.
    """
    base = tower_balance(row, riser_contents_density_kg_m3)
    loads = []
    for jumper in jumpers:
        if (jumper["end_b"].get("buoy_name") != row["can_name"]
                or jumper["end_b"].get("buoy_initial_position_m") != row["buoyancy_can"]["initial_position_m"]
                or jumper["source_dir"] != row["source_dir"]):
            raise ValueError(f"jumper {jumper['id']!r} does not hang from can {row['can_name']!r} "
                             f"of {row['id']!r}")
        loads.append(jumper_can_load(jumper))
    if not loads:
        raise ValueError("no jumper given; use tower_balance")
    jumper_total = sum(item["vertical_load_on_can_n"] for item in loads)
    suspended = base["suspended_weight_n"] + jumper_total
    buoyancy = base["can_net_buoyancy_n"]
    return {"can_net_buoyancy_n": buoyancy, "suspended_weight_n": suspended,
            "jumper_vertical_load_n": jumper_total, "jumpers": loads,
            "base_uplift_n": buoyancy - suspended,
            "uplift_ratio": buoyancy / suspended if suspended > 0 else None,
            "basis": "static screen; jumpers by elastic catenary at the can's initial "
                     "position; coating, can offset and base foundation excluded"}


def _bundle_ends(H: float, v_base: float, w: float, length: float, ea: float
                 ) -> tuple[float, float]:
    """Span and rise of the line bundle from its base, m; ``H = 0`` is vertical."""
    if H <= 1e-12 * max(abs(v_base), w * length):
        return 0.0, length + (w * length**2 / 2.0 + v_base * length) / ea
    return _elastic_catenary_ends(H, v_base, w, length, ea)


def _jumper_is_slack(jumper: dict[str, Any], can_shift_m: list[float]) -> bool:
    """True when the jumper is longer than its chord with End B moved by ``can_shift_m``."""
    from digitalmodel.riser_database.flexible_jumper_cases import end_positions_m

    length = sum(float(s["length_m"]) for s in jumper["sections"])
    a_end, b_end = end_positions_m(jumper)
    b_end = [b + d for b, d in zip(b_end, can_shift_m)]
    return length > math.dist(a_end, b_end) * (1.0 + 1e-9)


_OFFSET_TOLERANCE_M = 1e-9


def can_static_offset(row: dict[str, Any], jumpers: Iterable[dict[str, Any]],
                      riser_contents_density_kg_m3: float | None = None, *,
                      tolerance_m: float = _OFFSET_TOLERANCE_M, max_iterations: int = 500
                      ) -> dict[str, Any]:
    """Static position of the can under its jumper loads, by force balance, m and N.

    The support pipe and the risers are taken together as one elastic line
    (the bundle) from the mean of their base points to the mean of their
    connections on the can, with the summed submerged weight per metre ``w``
    (:func:`line_submerged_weight_n_m`) and the summed axial stiffness
    ``EA = sum E A_s``; every line must have the same length. The can is a
    point that translates without rotation (it starts level in the example).
    At each iterate the jumpers' loads come from :func:`jumper_can_load` with
    End B moved by the can's shift; their plan forces sum to a horizontal
    force ``H`` and their vertical loads lower the bundle's top tension to
    ``V_top = (rho V - M) g - sum V_j``. The bundle then hangs from its base
    as an elastic catenary (Irvine, Cable Structures, 1981, both ends fixed;
    the form of :func:`jumper_can_load`) with base tension ``V_top - w L`` and
    span along the direction of ``H``, which places its top and so the can.
    The shift is iterated (fixed point) until it changes by less than
    ``tolerance_m``. The step is safeguarded: the relaxation is halved when
    the change grows, and a step that would make any jumper taut (no longer
    than its chord) is halved until every jumper hangs slack. If the trial
    loads exhaust the uplift, the next step uses zero base tension. From
    then on the tolerance is capped at the default 1e-9 m to resolve the
    tension sign even when a coarser displacement was requested. A
    displacement is accepted only when the forces recomputed at it place the
    can within ``tolerance_m`` of it again and give positive base tension;
    otherwise the iteration continues (a converged zero-tension trial is
    refused). The returned forces, bundle top and chord angle all use the
    accepted position.

    ``jumpers`` may be empty: the bundle then stands vertical above its base.
    Refuses lines of different length, jumpers of another can and a base
    tension that is not positive. Initial can coordinates must agree and any
    contents density override must be finite and non-negative.
    ``tolerance_m`` must be a finite positive real and ``max_iterations`` a
    positive whole number (Python or NumPy integer, or an integral float).
    Bending stiffness of the lines, current,
    can rotation and the base foundation are not carried; the result is a
    static screen, not the solver's static solution.
    """
    lines = [row["tower"], *row["risers"]]
    if len({float(p["length_m"]) for p in lines}) != 1:
        raise ValueError("the tower and risers must have the same length to form one bundle")
    for pipe in lines:
        if pipe["base_z_relative_to"] != "seabed":
            raise ValueError(f"{pipe['line_name']}: the base must be on the seabed")
    if riser_contents_density_kg_m3 is not None:
        validate.non_negative("riser_contents_density_kg_m3", riser_contents_density_kg_m3)
    tolerance_m = validate.positive("tolerance_m", tolerance_m)
    iterations = validate.positive("max_iterations", max_iterations)
    if not iterations.is_integer():
        raise ValueError(f"max_iterations must be a whole number, got {max_iterations!r}")
    max_iterations = int(iterations)
    initial = list(row["buoyancy_can"]["initial_position_m"])
    jumpers = list(jumpers)
    for jumper in jumpers:
        if jumper["end_b"].get("buoy_initial_position_m") != initial:
            raise ValueError(f"jumper {jumper['id']!r} has a different initial can position")
        if (jumper["end_b"].get("buoy_name") != row["can_name"]
                or jumper["source_dir"] != row["source_dir"]):
            raise ValueError(f"jumper {jumper['id']!r} does not hang from can {row['can_name']!r} "
                             f"of {row['id']!r}")
    rho = row["source_environment"]["water_density_kg_m3"]
    length = float(row["tower"]["length_m"])
    w = line_submerged_weight_n_m(row["tower"], rho) + sum(
        line_submerged_weight_n_m(r, rho, riser_contents_density_kg_m3) for r in row["risers"])
    ea = sum(p["youngs_modulus_pa"] * math.pi / 4 * (p["outer_diameter_m"] ** 2
                                                       - p["inner_diameter_m"] ** 2)
             for p in lines)
    n = len(lines)
    seabed = -float(row["water_depth_m"])
    bases = [[p["base_position_m"][0], p["base_position_m"][1], seabed + p["base_position_m"][2]]
             for p in lines]
    base = [sum(b[i] for b in bases) / n for i in range(3)]
    top_on_can = [sum(p["top_on_can_m"][i] for p in lines) / n for i in range(3)]
    buoyancy = can_net_buoyancy_n(row)

    def forces(displacement: list[float]):
        loads = [jumper_can_load(j, can_shift_m=displacement) for j in jumpers]
        fx = sum(ld["horizontal_tension_n"] * ld["horizontal_direction_on_can"][0] for ld in loads)
        fy = sum(ld["horizontal_tension_n"] * ld["horizontal_direction_on_can"][1] for ld in loads)
        H = math.hypot(fx, fy)
        v_top = buoyancy - sum(ld["vertical_load_on_can_n"] for ld in loads)
        v_base = v_top - w * length
        ux, uy = (fx / H, fy / H) if H > 0 else (0.0, 0.0)
        return loads, H, ux, uy, v_top, v_base

    shift = [0.0, 0.0, 0.0]
    relaxation, previous_change = 1.0, None
    for iteration in range(1, max_iterations + 1):
        _, H, ux, uy, _, v_base = forces(shift)
        # Trial loads can exhaust the uplift before the can moves. Use the
        # limiting taut geometry for the step only, then check the actual load.
        if v_base <= 0.0:
            tolerance_m = min(tolerance_m, _OFFSET_TOLERANCE_M)
        span, rise = _bundle_ends(H, max(v_base, 0.0), w, length, ea)
        top = [base[0] + span * ux, base[1] + span * uy, base[2] + rise]
        new = [top[i] - top_on_can[i] - initial[i] for i in range(3)]
        change = math.dist(new, shift)
        if change < tolerance_m:
            # PR #8827 review round 2: accept the displacement only when the
            # forces recomputed there are taut and place the can within the
            # tolerance; a zero-tension trial step alone proves neither.
            loads, H, ux, uy, v_top, v_base = forces(new)
            if v_base <= 0.0:
                tolerance_m = min(tolerance_m, _OFFSET_TOLERANCE_M)
            span, rise = _bundle_ends(H, max(v_base, 0.0), w, length, ea)
            top = [base[0] + span * ux, base[1] + span * uy, base[2] + rise]
            check = [top[i] - top_on_can[i] - initial[i] for i in range(3)]
            if math.dist(check, new) < tolerance_m:
                shift = new
                break
        # Safeguarded step (#8322 review): halve the relaxation when the map
        # overshoots, and shorten a step that would turn any jumper taut.
        if previous_change is not None and change > previous_change:
            relaxation *= 0.5
        previous_change = change
        step = [relaxation * (new[i] - shift[i]) for i in range(3)]
        for _ in range(60):
            trial = [shift[i] + step[i] for i in range(3)]
            if all(_jumper_is_slack(j, trial) for j in jumpers):
                break
            step = [0.5 * s for s in step]
        else:
            raise ValueError("no can step keeps every jumper longer than its chord")
        shift = trial
    else:
        raise ValueError(f"can offset did not converge in {max_iterations} iterations")
    can = row["buoyancy_can"]
    stack_top = can["stack_base_centre_m"][2] + sum(c["length_m"] for c in can["cylinders"])
    if initial[2] + shift[2] + stack_top > 0:
        raise ValueError("can crosses the surface, full submergence required for this balance")
    if not v_base > 0:
        raise ValueError(f"base tension {v_base:.3f} N is not positive at the solved position")
    return {
        "can_shift_m": shift,
        "can_position_m": [initial[i] + shift[i] for i in range(3)],
        "bundle_base_position_m": base, "bundle_top_position_m": top,
        "bundle_base_spread_m": max(math.dist(b, base) for b in bases),
        "bundle_submerged_weight_n_m": w, "bundle_axial_stiffness_n": ea,
        "can_net_buoyancy_n": buoyancy, "horizontal_force_n": H,
        "horizontal_direction": [ux, uy],
        "top_vertical_tension_n": v_top, "base_vertical_tension_n": v_base,
        "bundle_chord_angle_deg": math.degrees(math.atan2(span, rise)),
        "jumpers": loads, "iterations": iteration,
        "basis": "static screen: tower and risers as one elastic catenary bundle, can as a "
                 f"translating point, {len(loads)} jumper{'s' if len(loads) != 1 else ''} "
                 "by elastic catenary at the solved can position; "
                 "bending stiffness, current, can rotation and base foundation excluded",
    }
