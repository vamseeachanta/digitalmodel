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
solver-neutral case specs. Nothing is run in a licensed solver.

Limits:
- The balance leaves out the flexible jumpers hung from the can (catalogued
  separately, #7302) and any coating; it is a static screen, not the static
  solution, which the solver finds.
- The base is the example's anchor point; base foundation, tether and
  flex-joint or stress-joint data are not given in the example and are
  recorded as not established.
- Normal drag is the first (subcritical) value of the example's Reynolds
  number drag table. Sea states other than the row's own and contents other
  than the row's own are parametric inputs, not site data.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any, Iterable

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)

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


def _include(source_dir: Path, name: str) -> Any:
    return yaml.safe_load((source_dir / "includes" / name).read_text(encoding="utf-8"))


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    return next(item for item in items if item["Name"] == name)


def _pipe(line: dict[str, Any], types: list[dict[str, Any]], tables: dict[str, list],
          can_name: str) -> dict[str, Any]:
    sections = line[_SECTIONS]
    if len({name for name, _length, _segment in sections}) != 1:
        raise ValueError("tower lines must have one line type")
    lt = _named(types, sections[0][0])
    if lt.get("Category") != "Homogeneous pipe":
        raise ValueError("tower lines must be homogeneous pipe")
    top, bottom = line[_CONNECTION]
    if top[0] != can_name:
        raise ValueError("tower line End A must be on the buoyancy can")
    cd = lt["Cdn"]
    return {
        "line_name": line["Name"],
        "line_type": lt["Name"],
        "outer_diameter_m": float(lt["OD"]),
        "inner_diameter_m": float(lt["ID"]),
        "steel_density_kg_m3": float(lt["MaterialDensity"]) * 1000.0,
        "youngs_modulus_pa": float(lt["E"]) * 1000.0,
        "poisson_ratio": float(lt["PoissonRatio"]),
        "normal_drag_coefficient": (float(tables[cd][0][1]) if isinstance(cd, str)
                                    else float(cd)),
        "normal_added_mass_coefficient": float(lt["Can"]),
        "length_m": sum(float(length) for _name, length, _segment in sections),
        "contents_density_kg_m3": float(line["ContentsDensity"]) * 1000.0,
        "top_on_can_m": [float(v) for v in top[1:4]],
        "base_position_m": [float(v) for v in bottom[1:4]],
        "base_z_relative_to": "seabed" if bottom[0] == "Anchored" else bottom[0],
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
    od, id_ = pipe["outer_diameter_m"], pipe["inner_diameter_m"]
    rho_c = (pipe["contents_density_kg_m3"] if contents_density_kg_m3 is None
             else float(contents_density_kg_m3))
    steel = math.pi / 4 * (od**2 - id_**2)
    return (pipe["steel_density_kg_m3"] * steel + rho_c * math.pi / 4 * id_**2
            - water_density_kg_m3 * math.pi / 4 * od**2) * STANDARD_GRAVITY


def tower_balance(row: dict[str, Any],
                  riser_contents_density_kg_m3: float | None = None) -> dict[str, float | str]:
    """Suspended weight, base uplift and uplift ratio of the tower, N.

    The support pipe keeps its own contents; ``riser_contents_density_kg_m3``
    replaces the risers' contents when given. Jumpers are excluded.
    """
    rho = row["source_environment"]["water_density_kg_m3"]
    suspended = line_submerged_weight_n_m(row["tower"], rho) * row["tower"]["length_m"]
    for riser in row["risers"]:
        suspended += (line_submerged_weight_n_m(riser, rho, riser_contents_density_kg_m3)
                      * riser["length_m"])
    buoyancy = can_net_buoyancy_n(row)
    return {"can_net_buoyancy_n": buoyancy, "suspended_weight_n": suspended,
            "base_uplift_n": buoyancy - suspended,
            "uplift_ratio": buoyancy / suspended if suspended > 0 else math.inf,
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
    ``direction_deg``, Dean stream). The row's cited current is carried.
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
    for row in rows:
        env = row["source_environment"]
        cited_contents = {r["contents_density_kg_m3"] for r in row["risers"]}
        for sea_state in sea_states:
            if sea_state["name"] == "source":
                trains = [dict(t) for t in env["wave_trains"]]
                wave_source = "cited: row source environment"
            else:
                trains = _positive_trains(sea_state.get("trains") or [])
                wave_source = "parametric input, not site data"
            for density in contents:
                density = float(density)
                risers = [{**r, "contents_density_kg_m3": density} for r in row["risers"]]
                cases.append({
                    "case_id": f"{row['id']}_{sea_state['name']}_c{density:g}".replace(".", "p"),
                    "geometry": {"type": "hybrid_riser_tower", "tower_type": row["tower_type"],
                                 "buoyancy_can": json.loads(json.dumps(row["buoyancy_can"])),
                                 "tower": dict(row["tower"]), "risers": risers},
                    "environment": {"water_depth_m": row["water_depth_m"],
                                    "water_density_kg_m3": env["water_density_kg_m3"],
                                    "wave_trains": trains, "wave_source": wave_source,
                                    "current": dict(env["current"]),
                                    "current_source": "cited: row source environment"},
                    "soil": "not established: base foundation not given in the source",
                    "load_case": {"type": "regular_wave_trains", "sea_state": sea_state["name"],
                                  "riser_contents_density_kg_m3": density,
                                  "contents_source": ("cited: row contents"
                                                      if cited_contents == {density}
                                                      else "parametric input")},
                    "hand_checks": tower_balance(row, density),
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "source_dir": row["source_dir"], "gaps": list(row["gaps"])},
                })
    return cases
