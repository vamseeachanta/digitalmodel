"""Landing-string joints: cited catalogue and joint-by-joint tension screen (#7294).

The catalogue in ``data/landing_string_joints/`` holds one row per public
landing-string data sheet: tube, tool joint and operational data in the sheet's
own units, "New" column, with the "Premium, 80 % remaining body wall" column in
``premium``. The first rows are the two 6-5/8 in TWDP S-135 landing-string
sheets DP-6.625-04 and DP-6.625-05 of Odfjell Technology.

Joint model
-----------
The sheets give no tool-joint tong lengths or upset dimensions (``gaps``), so a
joint is not split into tube, upsets and tool joints. ``equivalent_section``
writes one joint type as a uniform section that carries the sheet's own
per-metre totals over the built-in length (shoulder to shoulder):

* outer area = closed-end displacement, bore area = capacity, so the steel area
  is the open-end displacement;
* steel density = adjusted weight / open-end displacement, so the weight in air
  per metre is the sheet's adjusted weight (tube, upsets and tool joints).

``tension_screen`` stacks joint types top to bottom and solves the static axial
ledger of ``digitalmodel.drilling_riser.landing_string`` (hydrostatic fluids,
effective payload): hook load and effective tension are therefore exact for the
sheet weights and volumes. At the top of each joint type it reports the tube
wall tension ``Tw = Te - p_o A_o + p_i A_i`` with the tube body areas, and two
utilisations against the sheet's tensile yields times the caller's allowable
ratio: tube body and tool joint. The criterion is ``Tw <= ratio x tensile
yield``; the ratio is a caller input with a named source, not a code value.

The stretch is an upper bound: it takes the whole length as tube body (tool
joints and upsets are stiffer). Not established: slip crush, combined tension
and torsion or pressure (von Mises), dynamic heave loads, tool-joint make-up
and shoulder separation, and bending.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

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
from digitalmodel.drilling_riser.landing_string import (
    LandingStringCase,
    Payload,
    Quantity,
    StringSection,
    analyse_landing_string,
)

DATABASE = "landing_string_joints"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

IN = 0.0254  # m per in
FT = 0.3048  # m per ft
LB = 0.45359237  # kg per lb
LBF = 4.4482216152605  # N per lbf
L_PER_M = 1.0e-3  # m3/m per l/m
CONDITIONS = ("new", "premium")
NOT_ESTABLISHED = (
    "slip crush: the sheets give no slip-crush capacity",
    "combined tension with torsion or pressure (von Mises): not checked by this screen",
    "dynamic heave loads, bending and tool joint shoulder separation: not checked",
    "tool joint and upset lengths: the joint is one equivalent section, so the stretch is an upper bound",
)


def load_joints(directory: str | Path = DATABASE_DIR) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema, citations or geometry fail.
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
    rows = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        if row["tube_id_in"] >= row["tube_od_in"] or row["tool_joint_id_in"] >= row["tool_joint_od_in"]:
            raise CatalogueValidationError("bore must be below outer diameter")
        if row["capacity_l_m"] >= row["closed_end_displacement_l_m"]:
            raise CatalogueValidationError("capacity must be below closed-end displacement")
        rows.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return rows


def joint_row(row_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Return one validated row by id."""
    for row in load_joints(directory):
        if row["id"] == row_id:
            return row
    raise KeyError(row_id)


def equivalent_section(row: dict[str, Any]) -> dict[str, float]:
    """Uniform section in SI carrying the sheet's weight, capacity and displacement."""
    a_o = row["closed_end_displacement_l_m"] * L_PER_M
    a_i = row["capacity_l_m"] * L_PER_M
    return {
        "outer_diameter_m": math.sqrt(4 * a_o / math.pi),
        "inner_diameter_m": math.sqrt(4 * a_i / math.pi),
        "steel_density_kg_m3": row["adjusted_weight_lb_ft"] * LB / FT / (a_o - a_i),
        "joint_length_m": row["built_in_length_ft"] * FT,
    }


def _number(value: Any, name: str, *, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'> 0' if positive else '>= 0'}")
    return float(value)


def tension_screen(stack: list[tuple[str, int]], *, payload_n: float, overpull_n: float,
                   inside_fluid_density_kg_m3: float, outside_fluid_density_kg_m3: float,
                   surface_pressure_pa: float, gravity_m_s2: float, youngs_modulus_pa: float,
                   allowable_ratio: float, source: str, condition: str = "new",
                   directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Static tension screen of a joint-by-joint stack, listed top to bottom.

    ``stack`` is a list of (row id, number of joints). ``payload_n`` is an
    effective force (weight in fluid of hanger and completion). ``condition``
    selects the sheet's "new" or "premium" (80 % remaining body wall) tensile
    yields; weights and volumes are the sheet's single operational column.
    ``source`` names where the caller's numbers come from; it is required.
    """
    if not isinstance(source, str) or not source.strip():
        raise ValueError("source of the caller inputs is required")
    if condition not in CONDITIONS:
        raise ValueError(f"condition must be one of {CONDITIONS}")
    ratio = _number(allowable_ratio, "allowable_ratio", positive=True)
    if ratio > 1.0:
        raise ValueError("allowable_ratio must be <= 1")
    if not stack:
        raise ValueError("stack: at least one joint type is required")
    rows = {r["id"]: r for r in load_joints(directory)}
    rho_i = _number(inside_fluid_density_kg_m3, "inside_fluid_density_kg_m3")
    rho_o = _number(outside_fluid_density_kg_m3, "outside_fluid_density_kg_m3")
    p_s = _number(surface_pressure_pa, "surface_pressure_pa")
    g = _number(gravity_m_s2, "gravity_m_s2", positive=True)
    e = _number(youngs_modulus_pa, "youngs_modulus_pa", positive=True)
    payload = _number(payload_n, "payload_n")
    overpull = _number(overpull_n, "overpull_n")
    src = source.strip()

    def q(value: float, unit: str, status: str = "assumed", basis: str = src) -> Quantity:
        return Quantity(value, unit, status, basis)

    used, sections = [], []
    for row_id, count in stack:
        if isinstance(count, bool) or not isinstance(count, int) or count < 1:
            raise ValueError("joint count must be a positive integer")
        row = rows[row_id]
        eq = equivalent_section(row)
        cited = f"data/{DATABASE} row {row_id}: {row['citation']['publisher']} {row['spec_no']}"
        sections.append(StringSection(
            f"{row_id} x {count}", q(eq["outer_diameter_m"], "m", "cited", cited),
            q((eq["outer_diameter_m"] - eq["inner_diameter_m"]) / 2, "m", "cited", cited),
            q(count * eq["joint_length_m"], "m", "cited", cited),
            q(eq["steel_density_kg_m3"], "kg/m3", "cited", cited), q(e, "Pa")))
        used.append((row, count))
    result = analyse_landing_string(LandingStringCase(
        tuple(sections), Payload(q(payload, "N"), "effective"), q(rho_i, "kg/m3"),
        q(rho_o, "kg/m3"), q(p_s, "Pa"), q(overpull, "N"), q(g, "m/s2")))

    out, stretch = [], 0.0
    for (row, count), sec in zip(used, result.sections):
        tube = row if condition == "new" else row["premium"]
        od = tube["tube_od_in"] * IN
        bore = od - 2 * tube["tube_wall_in"] * IN
        a_o, a_i = math.pi * od**2 / 4, math.pi * bore**2 / 4

        def wall(te: float, z: float) -> float:
            return te - rho_o * g * z * a_o + (p_s + rho_i * g * z) * a_i

        tw_top = wall(sec.effective_tension_top_n, sec.depth_top_m)
        tw_bot = wall(sec.effective_tension_bottom_n, sec.depth_bottom_m)
        stretch += (tw_top + tw_bot) / 2 * (sec.depth_bottom_m - sec.depth_top_m) / (e * (a_o - a_i))
        tube_yield = tube["tube_tensile_yield_lbf"] * LBF
        tj_yield = tube["tool_joint_tensile_yield_lbf"] * LBF
        out.append({
            "joint_id": row["id"], "joints": count,
            "depth_top_m": sec.depth_top_m, "depth_bottom_m": sec.depth_bottom_m,
            "effective_tension_top_n": sec.effective_tension_top_n,
            "tube_wall_tension_top_n": tw_top,
            "tube_tensile_yield_n": tube_yield, "tool_joint_tensile_yield_n": tj_yield,
            "tube_utilisation": tw_top / (ratio * tube_yield),
            "tool_joint_utilisation": tw_top / (ratio * tj_yield),
        })
    gov = max(out, key=lambda s: max(s["tube_utilisation"], s["tool_joint_utilisation"]))
    return {
        "hook_load_n": result.hook_load_n,
        "string_length_m": result.sections[-1].depth_bottom_m,
        "axial_stretch_upper_bound_m": stretch,
        "sections": out,
        "governing": {"section": gov["joint_id"],
                      "utilisation": max(gov["tube_utilisation"], gov["tool_joint_utilisation"])},
        "criterion": (f"tube wall tension at the top of each joint type <= {ratio} x sheet "
                      f"tensile yield ({condition} column), tube body and tool joint"),
        "input_source": src,
        "not_established": list(NOT_ESTABLISHED),
    }
